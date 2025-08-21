#lang racket

;; Naive CPS translation

(define-syntax cps
  (syntax-rules (λ)
    ;; Make sure to handle lambdas first
    [(cps (λ(x) body))
     (λ(k) (k (λ(x) (cps body))))]
    ;; Other binary lists are applications
    [(cps (fun arg))
     (λ(k) ((cps fun)
            (λ(f) ((cps arg)
                   (λ(x) ((f x) k))))))]
    ;; Otherwise, assume it is an identifier
    [(cps x)
     (λ(k) (k x))]))

(define ex1
  (cps (λ(f) (λ(x) (f (f x))))))

;; expands to
(define ex1*
  (λ(k)
    (k (λ(f)
         (λ(k) (k (λ(x)
                    (λ(k) ((λ(k) (k f))
                           (λ(f1) ((λ(k)
                                     ((λ(k) (k f))
                                      (λ(f2)
                                        ((λ(k) (k x))
                                         (λ(y)
                                           ((f2 y) k))))))
                                   (λ(z) ((f1 z) k))
                                  )))))))))))

;; Running the examples

(define (run m)
  (m identity))

(define (pure-fun f)
  (λ(x) (λ(k) (k (f x)))))

(define (run-example ex-cpsd)
  (run
   ((run
     ((run ex-cpsd)
      (pure-fun (λ(x) (* 2 (+ 1 x))))))
    9)))

;; A CPS transformation fused with application to the continuation

(define-syntax cps-apply
  (syntax-rules (λ)
    [(cps-apply (λ(x) body) k)
     (k (λ(x) (cps-apply body)))]
    [(cps-apply (fun arg) k)
     (cps-apply fun
      (λ(f) (cps-apply arg
             (λ(x) ((f x) k)))))]
    [(cps-apply val k)
     (k val)]
    [(cps-apply expr)
     (λ(k) (cps-apply expr k))]))

(define ex1-ap
  (cps-apply (λ(f) (λ(x) (f (f x))))))

;; Expands to
(define ex1-ap*
  (λ(k)
    (k (λ(f)
         (λ(k) (k (λ(x)
                    (λ(k) ((λ(f1)
                             ((λ(f2)
                                ((λ(x1)
                                   ((f2 x1)
                                    (λ(y)
                                      ((f1 y) k)))) x))
                              f))
                           f)))))))))

;; A one-pass, administrative-normal CPS transformation

(define-for-syntax (syntactic-value? stx)
  (syntax-case stx (λ)
    [(λ(x) body) #t]
    [x (identifier? #'x)]))

(define-syntax (cps-value stx)
  (syntax-case stx (λ)
    [(cps-value (λ(x) body))
     #'(λ(x) (cps-comp body))]
    [(cps-value x)
     (identifier? #'x)
     #'x]))

(define-syntax (cps-comp stx)
  (syntax-case stx ()
    [(cps-comp val k)
     (syntactic-value? #'val)
     #'(k (cps-value val))]
    [(cps-comp (fun arg) k)
     (and (syntactic-value? #'fun)
          (syntactic-value? #'arg))
     #'(((cps-value fun) (cps-value arg)) k)]
    [(cps-comp (fun arg) k)
     (syntactic-value? #'fun)
     #'(cps-comp arg
                 (λ(x) (cps-comp (fun x) k)))]
    [(cps-comp (fun arg) k)
     #'(cps-comp fun
                 (λ(f) (cps-comp (f arg) k)))]
    [(cps-comp expr)
     #'(λ(k) (cps-comp expr k))]))

(define ex1-ad
  (cps-comp (λ(f) (λ(x) (f (f x))))))

(define ex1-ad*
  (λ(k) (k (λ(f)
             (λ(k) (k (λ(x)
                        (λ(k) ((f x)
                               (λ(y) ((f y) k))
                              )))))))))
