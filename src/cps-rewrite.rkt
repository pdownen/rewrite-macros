#lang racket

(define (run m)
  (after m identity))

;; Following monadic operations by a continuation

(define-syntax-rule
  (after-return (val) k)
  (resume k val))

(define (return val)
  (λ(k) (after-return (val) k)))

(define-syntax after-bind
  (syntax-rules (λ)
    [(after-bind (m (λ(x) body)) k)
     (after (let-val [x m] body) k)]
    [(after-bind (m f) k)
     (after m (λ(x) (after (f x) k)))]))

(define (bind m f)
  (λ(k) (after-bind (m f) k)))

(define-for-syntax (atomic-literal? expr)
  (or (number? expr)
      (boolean? expr)
      (string? expr)))

(define-for-syntax (capture-identifier? params expr)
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
           (not (capture-identifier? params expr)))))

(define-syntax (after-let-val stx)
  (syntax-case stx ()
    [(after-let-val ([name comp] body) cont)
     (noncapture? #'name #'cont)
     #'(after comp (λ(name) (after body cont)))]
    [(after-let-val ([name comp] body) cont)
     #'(let ([k cont])
         (after comp (λ(name) (after body k))))]))

(define-syntax-rule
  (let-val [id comp] body)
  (λ(k) (after-let-val ([id comp] body) k)))

;; Check that let-val respects static scope
(run
 (let ([y 1])
   (let-val [z (let-val [y (return 2)]
                 (return y))]
     (return (list y z)))))

;; Returning lambdas and calling functions with a continuation

(define-syntax-rule
  (after-ret-λ (params body) cont)
  (resume cont (λ params body)))

(define-syntax-rule
  (ret-λ params body)
  (return (λ params body)))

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

;; Generalized rewriting macros

(define-for-syntax after-operation-rewrite
  (list [cons #'return   #'after-return]
        [cons #'bind     #'after-bind]
        [cons #'let-val  #'after-let-val]
        [cons #'ret-λ    #'after-ret-λ]
        [cons #'call     #'after-call]))

(define-syntax (after stx)
  (syntax-case stx ()
    [(after (op . args) cont)
     (and (identifier? #'op)
          (assoc #'op
                 after-operation-rewrite
                 free-identifier=?))
     (with-syntax
         ([after-op
           (cdr (assoc
                 #'op
                 after-operation-rewrite
                 free-identifier=?))])
       #'(after-op args cont))]
    [(after comp cont)
     #'(comp cont)]))

(define-syntax resume-call-cont
  (syntax-rules ()
    [(resume-call-cont (() ms k) fun)
     (call-cxt (fun) ms k)]
    [(resume-call-cont ((f x ...) ms k) val)
     (call-cxt (f x ... val) ms k)]))

(define-syntax resume-call-rest-cont
  (syntax-rules ()
    [(resume-call-rest-cont ((f x ...) k)
                            y ...)
     (after (f x ... y ...) k)]
    [(resume-call-rest-cont ((f x ...) k)
                            y ... . zs)
     (after (apply f x ... y ... zs) k)]))

(define-for-syntax resume-continuation-rewrite
  (list [cons #'call-cont      #'resume-call-cont]
        [cons #'call-rest-cont #'resume-call-rest-cont]))

(define-syntax (resume stx)
  (syntax-case stx ()
    [(resume (op . args) . vals)
     (and (identifier? #'op)
          (assoc #'op
                 resume-continuation-rewrite
                 free-identifier=?))
     (with-syntax
         ([resume-cont
           (cdr (assoc
                 #'op
                 resume-continuation-rewrite
                 free-identifier=?))])
       #'(resume-cont args . vals))]
    [(resume cont val ...)
     #'(cont val ...)]
    [(resume cont val ... . rest)
     #'(apply cont val ... rest)]))

;; Automatic, administrative-normal CPS transformation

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

(define-syntax-rule
  (cps expr)
  (λ(k) (after-cps (expr) k)))

(begin-for-syntax
  (set! after-operation-rewrite
        (cons
         [cons #'cps #'after-cps]
         after-operation-rewrite)))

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
    [(chain (op arg ...) cmd1 cmd ...)
     (op arg ... (chain cmd1 cmd ...))]
    [(chain end)
     end]))

(define-syntax after-chain
  (syntax-rules ()
    [(after-chain ((op x ...) c1 c ...) k)
     (after (op x ... (chain c1 c ...)) k)]
    [(after-chain (end) k)
     (after end k)]))

(define-syntax (after-let stx)
  (syntax-case stx ()
    [(after-let (([x expr] ...) body) cont)
     (noncapture? #'(x ...) #'k)
     #'(let ([x expr] ...)
         (after body cont))]
    [(after-let (([x expr] ...) body) cont)
     #'(let ([x expr] ... [k cont])
         (after body k))]))

(begin-for-syntax
  (set! after-operation-rewrite
        (append
         (list [cons #'chain #'after-chain]
               [cons #'let   #'after-let])
         after-operation-rewrite)))

(define (run-example ex-comp)
  (run
   (chain
    (let-val [h ex-comp])
    (let ([double-inc (λ(x) (return (* 2 (+ 1 x))))]))
    (let-val [g (h double-inc)])
    (let-val [y (g 9)])
    (return y))))

(define (run-example* ex-comp)
  (run
   (λ(k)
     (ex-comp
      (λ(h)
        (let ([double-inc
               (λ(x) (return
                      (* 2 (+ 1 x))))])
          ((h double-inc)
           (λ(g) ((g 9)
                  (λ(y) (k y)))))))))))

;; Multi-argument functions

(define ex4
  (cps (λ(f x y) (f x (f x y)))))

(define ex4*
  (λ(k) (k (λ(f x y)
             (λ(k) ((f x y)
                    (λ(z) ((f x z) k))))))))

(run
 (chain
  (let-val [h ex4])
  (let ([mult (λ(x y) (return (* x y)))]))
  (h mult 2 3)))

(run
 (λ(k) (ex4
        (λ(h) (let ([mult
                     (λ(x y)
                       (return (* x y)))])
                ((h mult 2 3) k))))))

;; Multiple-value returns

(define-syntax-rule
  (after-returns vals k)
  (resume k . vals))

(define (returns . vals)
  (λ(k) (after-returns vals k)))

(define-syntax after-binds
  (syntax-rules (λ)
    [(after-binds (m (λ params body)) k)
     (after (let-vals [params m] body) k)]
    [(after-binds (m f) k)
     (after m (λ xs (after (apply f xs) k)))]))

(define (binds m f)
  (λ(k) (after-binds (m f) k)))

(define-syntax (after-let-vals stx)
  (syntax-case stx ()
    [(after-let-vals ([ids m] bd) cont)
     (noncapture? #'ids #'cont)
     #'(after m (λ ids (after bd cont)))]
    [(after-let-vals ([ids m] bd) cont)
     #'(let ([k cont])
         (after m (λ ids (after bd k))))]))

(define-syntax-rule
  (let-vals [ids m] bd)
  (λ(k) (after-let-vals ([ids m] bd) k)))

;; Check that let-vals respects static scope
(run
 (let ([y 1])
   (let-vals [(a b) (let-vals [(y z) (returns 2 3)]
                      (returns z y))]
     (return (list a b y)))))

(begin-for-syntax
  (set!
   after-operation-rewrite
   (append
    (list [cons #'returns  #'after-returns]
          [cons #'binds    #'after-binds]
          [cons #'let-vals #'after-let-vals])
    after-operation-rewrite)))

(define ex5
  (λ(f x) (returns x (f x) (f (f x)))))

(run
 (chain
  (let ([inc (λ(x) (+ 1 x))]))
  (let-vals [(x y z) (ex5 inc 10)])
  (return (list x y z))))

(run
 (let ([inc (λ (x) (+ 1 x))])
   (λ(k) ((ex5 inc 10)
          (λ(x y z) (k (list x y z)))))))