#lang racket

(define (run m)
  (after m identity))

;; Following monadic operations by a continuation

(define (return val)
  (λ(k) (after-return (val) k)))

(define-syntax-rule
  (after-return (val) k)
  (resume k val))

(define (bind m f)
  (λ(k) (after-bind (m f) k)))

(define-syntax after-bind
  (syntax-rules (λ)
    [(after-bind (m (λ(x) body)) k)
     (after (let-val [x m] body) k)]
    [(after-bind (m f) k)
     (after m (λ(x) (after (f x) k)))]))

(define-syntax-rule
  (let-val [id comp] body)
  (λ(k) (after-let-val ([id comp] body) k)))

(define-for-syntax (atomic-literal? expr)
  (or (number? expr)
      (boolean? expr)
      (string? expr)))

(define-for-syntax
    (capture-identifier? params expr)
  (syntax-case params ()
    [id (identifier? #'id)
     (bound-identifier=? #'id expr)]
    [() #f]
    [(id . params) (identifier? #'id)
     (or (bound-identifier=? #'id expr)
         (capture-identifier? #'params expr))]))

(define-for-syntax (noncapture? params expr)
  (or (atomic-literal? (syntax->datum expr))
      (and (identifier? expr)
           (not (capture-identifier? params
                                     expr)))))

(define-syntax (after-let-val stx)
  (syntax-case stx ()
    [(after-let-val ([id m] bd) cont)
     (noncapture? #'id #'cont)
     #'(after m (λ(id) (after bd cont)))]
    [(after-let-val ([id m] bd) cont)
     #'(let ([k cont])
         (after m (λ(id) (after bd k))))]))

;; Check that let-val respects static scope
(run
 (let ([y 1])
   (let-val [z (let-val [y (return 2)]
                 (return y))]
     (return (list y z)))))

;; Returning lambdas and calling functions with a continuation

(define-syntax-rule
  (ret-λ params body)
  (return (λ params body)))

(define-syntax-rule
  (after-ret-λ (params body) cont)
  (resume cont (λ params body)))

(define-syntax-rule
  (call fun . args)
  (λ(k) (after-call (fun . args) k)))

(define-syntax-rule
  (after-call (fun . args) cont)
  (after fun (call-cont () args cont)))

(define-syntax call-cont
  (syntax-rules ()
    [(call-cont () comps k)
     (λ(f) (call-cxt (f) comps k))]
    [(call-cont (fun arg ...) comps k)
     (λ(x) (call-cxt (fun arg ... x) comps k))]))

(define-syntax call-cxt
  (syntax-rules ()
    [(call-cxt (fun arg ...) (next . comps) k)
     (after next (call-cont (fun arg ...) comps k))]
    [(call-cxt (fun arg ...) () k)
     (after (fun arg ...) k)]
    [(call-cxt (fun arg ...) rest k)
     (after rest (call-rest-cont (fun arg ...) k))]))

(define-syntax-rule
  (call-rest-cont (fun arg ...) k)
  (λ xs (after (apply fun arg ... xs) k)))

;; Rewriting `after` and `resume` to eliminate administrative redexes

(define-syntax after
  (syntax-rules
      (return bind let-val ret-λ call cps)
    [(after (return val) cont)
     (after-return (val) cont)]
    [(after (bind comp fun) cont)
     (after-bind (comp fun) cont)]
    [(after (let-val binding body) cont)
     (after-let-val (binding body) cont)]
    [(after (ret-λ params body) cont)
     (after-ret-λ (params body) cont)]
    [(after (call fun . args) cont)
     (after-call (fun . args) cont)]
    [(after (cps expr) cont)
     (after-cps (expr) cont)]
    [(after comp cont)
     (comp cont)]))

(define-syntax resume
  (syntax-rules (call-cont call-rest-cont)
    [(resume (call-cont () ms k) f)
     (call-cxt (f) ms k)]
    [(resume (call-cont (f x ...) ms k) val)
     (call-cxt (f x ... val) ms k)]
    [(resume (call-rest-cont (f x ...) k)
             y ...)
     (after (f x ... y ...) k)]
    [(resume (call-rest-cont (f x ...) k)
             y ... . zs)
     (after (apply f x ... y ... zs) k)]
    [(resume k val ...)
     (k val ...)]
    [(resume k val ... . rest)
     (apply k val ... rest)]))

;; Automatic, administrative-normal CPS transformation

(define-syntax-rule
  (cps expr)
  (λ(k) (after-cps (expr) k)))

(define-syntax after-cps
  (syntax-rules (λ return)
    [(after-cps ((λ params body)) cont)
     (after (ret-λ params (cps body)) cont)]
    [(after-cps ((fun arg ...)) cont)
     (after (call (cps fun) (cps arg) ...) cont)]
    [(after-cps ((return expr)) cont)
     (after (return expr) cont)]
    [(after-cps (other) cont)
     (after (return other) cont)]))

(define ex1
  (return
   (λ(f)
     (return
      (λ(x)
        (bind (f x) (λ(y) (f y))))))))

(define ex2
  (ret-λ(f)
    (ret-λ(x)
      (let-val [y (f x)]
        (f y)))))

(define ex2*
  (return
   (λ(f)
     (return
      (λ(x) (λ(k) ((f x)
                   (λ(y) ((f y) k)))))))))

(define ex3
  (cps (λ(f) (λ(x) (f (f x))))))

(define ex3*
  (λ(k) (k (λ(f)
             (λ(k) (k (λ(x)
                        (λ(k) ((f x)
                               (λ(y) ((f y) k)))))))))))

;; Chains of commands

(define-syntax chain
  (syntax-rules ()
    [(chain (op arg ...) command1 command ...)
     (op arg ... (chain command1 command ...))]
    [(chain end)
     end]))

(define-syntax after-chain
  (syntax-rules ()
    [(after-chain ((op arg ...) command1 command ...) k)
     (after (op arg ... (chain command1 command ...)) k)]
    [(after-chain (end) k)
     (after end k)]))

(define (run-example ex-comp)
  (run
   (chain
    (let-val [h ex-comp])
    (let ([double-inc (λ(x) (return (* 2 (+ 1 x))))]))
    (let-val [g (h double-inc)])
    (let-val [y (g 9)])
    (return y))))

;; Multi-argument functions

(define ex4
  (cps (λ(f x y) (f x (f x y)))))

(run
 (chain
  (let-val [h ex4])
  (let ([mult (λ(x y) (return (* x y)))]))
  (h mult 2 3)))

;; Multiple-value returns

(define (returns . vals)
  (λ(k) (after-returns vals k)))

(define-syntax-rule
  (after-returns vals k)
  (resume k . vals))

(define (binds m f)
  (λ(k) (after-binds (m f) k)))

(define-syntax after-binds
  (syntax-rules (λ)
    [(after-binds (m (λ params body)) k)
     (after (let-vals [params m] body) k)]
    [(after-binds (m f) k)
     (after m (λ xs (after (apply f xs) k)))]))

(define-syntax-rule
  (let-vals [params comp] body)
  (λ(k) (after-let-vals ([params comp] body) k)))

(define-syntax (after-let-vals stx)
  (syntax-case stx ()
    [(after-let-vals ([params comp] body) cont)
     (noncapture? #'params #'cont)
     #'(after comp (λ params (after body cont)))]
    [(after-let-vals ([params comp] body) cont)
     #'(let ([k cont])
         (after comp (λ params (after body k))))]))

;; Check that let-vals respects static scope
(run
 (let ([y 1])
   (let-vals [(a b) (let-vals [(y z) (returns 2 3)]
                      (returns z y))]
     (return (list a b y)))))

(define ex5
  (λ(f x) (returns x (f x) (f (f x)))))

(run
 (chain
  (let ([inc (λ(x) (+ 1 x))]))
  (let-vals [(x y z) (ex5 inc 10)])
  (return (list x y z))))