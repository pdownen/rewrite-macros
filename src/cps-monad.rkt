#lang racket

;; Using CPS computations and continuations

(define (run m)
  (after m identity))

(define (after comp cont)
  (comp cont))

(define-syntax resume
  (syntax-rules ()
    [(resume cont val ...)
     (cont val ...)]
    [(resume cont val ... . rest)
     (apply cont val ... rest)]))


;; Monadic return, bind, and do-like notation

(define (return val)
  (λ(k) (resume k val)))

(define (bind m f)
  (λ(k) (after m (λ(x) (after (f x) k)))))

(define-syntax-rule
  (let-val [name comp] body)
  (bind comp (λ(name) body)))

;; Returning lambdas and calling functions

(define-syntax-rule
  (ret-λ params body)
  (return (λ params body)))

(define-syntax-rule
  (call fun . args)
  (λ(k) (after fun (call-cont () args k))))

(define-syntax call-cont
  (syntax-rules ()
    [(call-cont () ms k)
     (λ(f) (call-cxt (f) ms k))]
    [(call-cont (f arg ...) ms k)
     (λ(x) (call-cxt (f arg ... x) ms k))]))

(define-syntax call-cxt
  (syntax-rules ()
    [(call-cxt (f x ...) (m . ms) k)
     (after m (call-cont (f x ...) ms k))]
    [(call-cxt (f x ...) () k)
     (after (f x ...) k)]
    [(call-cxt (f x ...) rest k)
     (after rest
            (call-rest-cont (f x ...) k))]))

(define-syntax-rule
  (call-rest-cont (fun arg ...) k)
  (λ xs (after (apply fun arg ... xs) k)))

;; Automatic CPS transformation

(define-syntax cps
  (syntax-rules (λ return)
    [(cps (λ params body))
     (ret-λ params (cps body))]
    [(cps (fun arg ...))
     (call (cps fun) (cps arg) ...)]
    [(cps (return expr))
     (return expr)]
    [(cps other)
     (return other)]))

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

(define ex3
  (cps (λ(f) (λ(x) (f (f x))))))

(define ex3*
  (return
   (λ(f)
     (return
      (λ(x)
        (λ(k) ((return f)
               (λ(f1) ((λ(k) ((return f)
                              (λ(f2)
                                ((return x)
                                 (λ(x1) ((f2 x1) k))))))
                       (λ(y) ((f1 y) k)))))))))))

;; Chaining several commands to run examples

(define-syntax chain
  (syntax-rules ()
    [(chain (op arg ...) cmd1 cmd ...)
     (op arg ... (chain cmd1 cmd ...))]
    [(chain end)
     end]))

(define (run-example ex-comp)
  (run
   (chain
    (let-val [h ex-comp])
    (let ([double-inc
           (λ(x) (return (* 2 (+ 1 x))))]))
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
  (λ(k) (resume k . vals)))

(define (binds m f)
  (λ(k)
    (after m (λ xs (after (apply f xs) k)))))

(define-syntax-rule
  (let-vals [params comp] body)
  (binds comp (λ params body)))

(define ex5
  (λ(f x) (returns x (f x) (f (f x)))))

(run
 (chain
  (let ([inc (λ(x) (+ 1 x))]))
  (let-vals [(x y z) (ex5 inc 10)])
  (return (list x y z))))