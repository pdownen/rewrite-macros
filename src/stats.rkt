#lang racket

;; Measurements on (syntax) trees

(define (average nums)
  (/ (apply + nums) (length nums)))

(define (to-float n)
  (+ 0.0 n))

; A version of map that works over proper and improper lists
(define (map* f lst)
  (match lst
    [`(,x . ,xs)
     `(,(f x) . ,(map* f xs))]
    [`() `()]
    [dotted (f dotted)]))

(define (make-proper-list lst)
  (match lst
    [`(,x . ,xs)
     `(,x . ,(make-proper-list xs))]
    [`() `()]
    [dotted `(,dotted)]))

;; Mapping over nested pairs as a tree, decending down both sides of a pair
(define (map-tree f t)
  (match t
    [`(,left . ,right)
     `(,(map-tree f left) . ,(map-tree f right))]
    [`() `()]
    [leaf (f leaf)]))

(define (rightmost lst)
  (match lst
    [`(,left . ,right) (rightmost right)]
    [end end]))

(define (flatten-append t xs)
  (match t
    [`(,left . ,right)
     (flatten-append left (flatten-append right xs))]
    [`() xs]
    [leaf (cons leaf xs)]))

(define (flatten t)
  (flatten-append t '()))

(define (literal? val)
  (or (symbol? val)
      (number? val)
      (string? val)
      (boolean? val)))

(define (quoted? expr)
  (match expr
    [(list 'quote _) #t]
    [(list 'quasiquote _) #t]
    [(list 'unquote _) #t]
    [(list 'unquote-splicing _) #t]
    [_ #f]))

(define (height t)
  (cond
    [(null? t) 0]
    [(pair? t) (+ 1 (apply max (make-proper-list (map* height t))))]
    [else      1]))

(define (num-atoms t)
  (length (flatten t)))

(define (num-tokens t)
  (cond
    [(quoted? t) (+ 1 (num-tokens (cadr t)))]
    [(null? t) 3]
    [(list? t) (apply + 2 (map num-tokens t))]
    [(pair? t) (apply + 3 (map num-tokens (make-proper-list t)))]
    [(literal? t) 1]
    [else 0+1i]))

;; Collecting code size statistics for a benchmark suite of syntax trees

(define (calc-stats t)
  `([height ,(height t)]
    [atoms ,(num-atoms t)]
    [tokens ,(num-tokens t)]))

(define empty-stats
  '([height 0] [atoms 0] [tokens 0]))

(define combine-stats
  (match-λ**
   [(`([height ,h1] [atoms ,a1] [tokens ,t1])
     `([height ,h2] [atoms ,a2] [tokens ,t2]))
    `([height ,(max h1 h2)]
      [atoms ,(+ a1 a2)]
      [tokens ,(+ t1 t2)])]))

(define (combine-stats* . args)
  (foldl combine-stats empty-stats args))

(define compare-stats
  (match-λ**
   [(`([height ,h1] [atoms ,a1] [tokens ,t1])
     `([height ,h2] [atoms ,a2] [tokens ,t2]))
    `([height ,(to-float (/ h2 h1))]
      [atoms ,(to-float (/ a2 a1))]
      [tokens ,(to-float (/ t2 t1))])]))

(define (group-stats stats)
  (match stats
    [`() `([height ()] [atoms ()] [tokens ()])]
    [`(([height ,h] [atoms ,a] [tokens ,t]) . ,more)
     (match (group-stats more)
       [`([height ,hs] [atoms ,as] [tokens ,ts])
        `([height (,h . ,hs)]
          [atoms (,a . ,as)]
          [tokens (,t . ,ts)])])]))

(define (average-stats stats)
  (match (group-stats stats)
    [`([height ,hs] [atoms ,as] [tokens ,ts])
     `([height ,(to-float (average hs))]
       [atoms ,(to-float (average as))]
       [tokens ,(to-float (average ts))])]))

(define (collect-stats benchmarks)
  (map
   (match-λ
    [`(,name . ,examples)
     `(,name ,(apply combine-stats* (map calc-stats examples)))])
   benchmarks))

(define (compare-results result1 result2)
  (map
   (match-λ
    [`(,name ,stats1)
     (match (assoc name result2)
       [`(,same-name ,stats2)
        `(,name ,(compare-stats stats1 stats2))]
       [#f `(,name no-comparison)])])
   result1))

;; Benchmarks of source code and its (naive / rewritten) macro expansions

(define cps-original
  '([ex1
     (return
      (λ(f)
        (return
         (λ(x)
           (bind (f x) (λ(y) (f y)))))))]
    [ex2
     (ret-λ(f)
           (ret-λ(x)
                 (let-val [y (f x)]
                          (f y))))]
    [ex3
     (cps (λ(f) (λ(x) (f (f x)))))]
    [run-example
     (run
      (chain
       (let-val [h ex-comp])
       (let ([double-inc
              (λ(x) (return (* 2 (+ 1 x))))]))
       (let-val [g (h double-inc)])
       (let-val [y (g 9)])
       (return y)))]
    [ex4
     (cps (λ(f x y) (f x (f x y))))]
    [test-ex4
     (run
      (chain
       (let-val [h ex4])
       (let ([mult (λ(x y) (return (* x y)))]))
       (h mult 2 3)))]
    [ex5
     (λ(f x) (returns x (f x) (f (f x))))]
    [test-ex5
     (run
      (chain
       (let ([inc (λ(x) (+ 1 x))]))
       (let-vals [(x y z) (ex5 inc 10)])
       (return (list x y z))))]))

(define cps-expand
  '([ex1
     (return (λ (f) (return (λ (x) (bind (f x) (λ (y) (f y)))))))]
    [ex2
     (return (λ (f) (return (λ (x) (bind (f x) (λ (y) (f y)))))))]
    [ex3
     (return
      (λ (f)
        (return
         (λ (x)
           (λ (k)
             ((return f)
              (λ (f)
                ((λ (k) ((return f) (λ (f) ((return x) (λ (x) ((f x) k))))))
                 (λ (x) ((f x) k))))))))))]
    [run-example
     (run
      (bind
       ex-comp
       (λ (h)
         (let ((double-inc (λ (x) (return (* 2 (+ 1 x))))))
           (bind (h double-inc) (λ (g) (bind (g 9) (λ (y) (return y)))))))))]
    [ex4
     (return
      (λ (f x y)
        (λ (k)
          ((return f)
           (λ (f)
             ((return x)
              (λ (x)
                ((λ (k)
                   ((return f)
                    (λ (f) ((return x) (λ (x) ((return y) (λ (x) ((f x x) k))))))))
                 (λ (x) ((f x x) k))))))))))]
    [test-ex4
     (run (bind ex4 (λ (h) (let ((mult (λ (x y) (return (* x y))))) (h mult 2 3)))))]
    [ex5
     (λ (f x) (returns x (f x) (f (f x))))]
    [test-ex5
     (run
      (let ((inc (λ (x) (+ 1 x))))
        (binds (ex5 inc 10) (λ (x y z) (return (list x y z))))))]))

(define cps-rewrite
  '([ex1
     (return (λ (f) (return (λ (x) (bind (f x) (λ (y) (f y)))))))]
    [ex2
     (return (λ (f) (return (λ (x) (λ (k) ((f x) (λ (y) ((f y) k))))))))]
    [ex3
     (λ (k) (k (λ (f) (λ (k) (k (λ (x) (λ (k) ((f x) (λ (x) ((f x) k))))))))))]
    [run-example
     (run
      (λ (k)
        (ex-comp
         (λ (h)
           (let ((double-inc (λ (x) (return (* 2 (+ 1 x))))))
             ((h double-inc) (λ (g) ((g 9) (λ (y) (k y))))))))))]
    [ex4
     (λ (k) (k (λ (f x y) (λ (k) ((f x y) (λ (x) ((f x x) k)))))))]
    [test-ex4
     (run
      (λ (k)
        (ex4 (λ (h) (let ((mult (λ (x y) (return (* x y))))) ((h mult 2 3) k))))))]
    [ex5
     (λ (f x) (returns x (f x) (f (f x))))]
    [test-ex5
     (run
      (let ((inc (λ (x) (+ 1 x))))
        (λ (k) ((ex5 inc 10) (λ (x y z) (k (list x y z)))))))]))

(define copat-original
  '([streams
     (define*
       ((takes s 0) = null)
       ((takes s 1) = (list (s 'head)))
       ((takes s n) = (cons (s 'head) (takes (s 'tail) (- n 1)))))
     (define* ((drops s 0) = s) ((drops s n) = (drops (s 'tail) (- n 1))))
     (define* ((zeroes 'head) = 0) ((zeroes 'tail) = zeroes))
     (define* (((count n) 'head) = n) (((count n) 'tail) = (count (+ n 1))))
     (define*
       (((stutter n) 'head) = n)
       ((((stutter n) 'tail) 'head) = n)
       ((((stutter n) 'tail) 'tail) = (stutter (+ n 1))))
     (define* (((always x) 'head) = x) (((always x) 'tail) = (always x)))
     (define*
       (((maps f xs) 'head) = (f (xs 'head)))
       (((maps f xs) 'tail) = (maps f (xs 'tail))))
     (define*
       (((iterate f x) 'head) = x)
       (((iterate f x) 'tail) = (iterate f (f x))))
     (define*
       (((zigzag xs ys) 'head) = (xs 'head))
       ((((zigzag xs ys) 'tail) 'head) = (ys 'head))
       ((((zigzag xs ys) 'tail) 'tail) = (zigzag (xs 'tail) (ys 'tail))))
     (define*
       (((evens xs) 'head) = (xs 'head))
       (((evens xs) 'tail) = (odds (xs 'tail))))
     (define (odds xs) (evens (xs 'tail)))]
    [arith
     (define*
       ((expr? n) (try-if (number? n)) = true)
       ((expr? `(add ,l ,r)) = (and (expr? l) (expr? r)))
       ((expr? _) = false))
     (define*
       ((eval n) (try-if (number? n)) = n)
       ((eval `(add ,l ,r)) = (+ (eval l) (eval r))))
     (define*
       ((list-nums n) (try-if (number? n)) = (list n))
       ((list-nums `(add ,l ,r)) = (append (list-nums l) (list-nums r))))]
    [arith-ext
     (define-object
       ((list-nums* n) (try-if (number? n)) = (list n))
       ((list-nums* `(add ,l ,r)) = (append (list-nums* l) (list-nums* r))))
     (define-object ((eval-num n) (try-if (number? n)) = n))
     (define-object ((eval-add `(add ,l ,r)) = (+ (eval-add l) (eval-add r))))
     (define-object ((eval-mul `(mul ,l ,r)) = (* (eval-mul l) (eval-mul r))))
     (define eval* (eval-num 'compose eval-add))
     (define-object ((eval-mul `(mul ,l ,r)) = (* (eval-mul l) (eval-mul r))))
     (define-object ((list-mul `(mul ,l ,r)) = (append (list-mul l) (list-mul r))))
     (define eval-arith (eval* 'compose eval-mul))
     (define list-nums-arith (list-nums* 'compose list-mul))
     (define-object eval-sub ((self `(sub ,l ,r)) = (- (self l) (self r))))
     (define list-sub (object ((self `(sub ,l ,r)) = (append (self l) (self r)))))
     (define eval-arith+sub (eval-arith 'compose eval-sub))
     (define list-nums-arith+sub (list-nums-arith 'compose list-sub))]
    [algebra
     (define-object ((eval-var env `(var ,x)) = (dict-ref env x)))
     (define (with-environment eval-ext)
       (object
        ((self env expr)
         (with-self
             (override-λ* self ((_ sub-expr) = (self env sub-expr)))
           (try-apply-forget eval-ext expr)))))
     (define eval-alg ((with-environment (eval-arith 'unplug)) 'compose eval-var))
     (define (fix-environment evaluator-ext env)
       (object ((_ expr) (try-apply-forget evaluator-ext env expr))))
     (define-object
       eval-alg*
       ((_ env expr)
        =
        (((fix-environment (eval-var 'unplug) env) 'compose eval-arith) expr)))]
    [constant-fold
     (define-object
       eval-add-safe
       ((self `(add ,l ,r)) = (self 'add (self l) (self r)))
       ((self 'add x y) (try-if (and (number? x) (number? y))) = (+ x y)))
     (define-object
       eval-mul-safe
       ((self `(mul ,l ,r)) = (self 'mul (self l) (self r)))
       ((self 'mul x y) (try-if (and (number? x) (number? y))) = (* x y)))
     (define-object
       eval-sub-safe
       ((self `(sub ,l ,r)) = (self 'sub (self l) (self r)))
       ((self 'sub x y) (try-if (and (number? x) (number? y))) = (- x y)))
     (define eval-arith-safe
       (eval-num 'compose eval-add-safe eval-mul-safe eval-sub-safe))
     (define-object ((leave-variables `(var ,x)) = `(var ,x)))
     (define-object
       reform-operations
       ((reform 'add l r) = (list 'add l r))
       ((reform 'mul l r) = (list 'mul l r))
       ((reform 'sub l r) = (list 'sub l r)))
     (define constant-fold
       (eval-arith-safe 'compose leave-variables reform-operations))]))

(define copat-expand
  '([streams
     (define takes
       (introspect
        (closed-cases
         (compose
          (λ (next)
            (λ (takes)
              (((λ (next)
                  (λ (self)
                    (match-λ*
                     ((and args (list s 0))
                      (((λ (_) (λ (_) null)) (λ (self) (apply (next self) args)))
                       self))
                     (args (apply (next self) args)))))
                next)
               takes)))
          (λ (next)
            (λ (takes)
              (((λ (next)
                  (λ (self)
                    (match-λ*
                     ((and args (list s 1))
                      (((λ (_) (λ (_) (list (s 'head))))
                        (λ (self) (apply (next self) args)))
                       self))
                     (args (apply (next self) args)))))
                next)
               takes)))
          (λ (next)
            (λ (takes)
              (((λ (next)
                  (λ (self)
                    (case-λ
                     ((s n)
                      (((λ (_) (λ (_) (cons (s 'head) (takes (s 'tail) (- n 1)))))
                        (λ (self) ((next self) s n)))
                       self))
                     (args (apply (next self) args)))))
                next)
               takes)))))))
     (define drops
       (introspect
        (closed-cases
         (compose
          (λ (next)
            (λ (drops)
              (((λ (next)
                  (λ (self)
                    (match-λ*
                     ((and args (list s 0))
                      (((λ (_) (λ (_) s)) (λ (self) (apply (next self) args)))
                       self))
                     (args (apply (next self) args)))))
                next)
               drops)))
          (λ (next)
            (λ (drops)
              (((λ (next)
                  (λ (self)
                    (case-λ
                     ((s n)
                      (((λ (_) (λ (_) (drops (s 'tail) (- n 1))))
                        (λ (self) ((next self) s n)))
                       self))
                     (args (apply (next self) args)))))
                next)
               drops)))))))
     (define zeroes
       (introspect
        (closed-cases
         (compose
          (λ (next)
            (λ (zeroes)
              (((λ (next)
                  (λ (self)
                    (match-λ*
                     ((and args (list 'head))
                      (((λ (_) (λ (_) 0)) (λ (self) (apply (next self) args)))
                       self))
                     (args (apply (next self) args)))))
                next)
               zeroes)))
          (λ (next)
            (λ (zeroes)
              (((λ (next)
                  (λ (self)
                    (match-λ*
                     ((and args (list 'tail))
                      (((λ (_) (λ (_) zeroes)) (λ (self) (apply (next self) args)))
                       self))
                     (args (apply (next self) args)))))
                next)
               zeroes)))))))
     (define count
       (introspect
        (closed-cases
         (compose
          (λ (next)
            (λ (count)
              (((λ (next)
                  (λ (self)
                    (case-λ
                     ((n)
                      (((λ (next)
                          (λ (self)
                            (match-λ*
                             ((and args (list 'head))
                              (((λ (_) (λ (_) n))
                                (λ (self) (apply (next self) args)))
                               self))
                             (args (apply (next self) args)))))
                        (λ (self) ((next self) n)))
                       self))
                     (args (apply (next self) args)))))
                next)
               count)))
          (λ (next)
            (λ (count)
              (((λ (next)
                  (λ (self)
                    (case-λ
                     ((n)
                      (((λ (next)
                          (λ (self)
                            (match-λ*
                             ((and args (list 'tail))
                              (((λ (_) (λ (_) (count (+ n 1))))
                                (λ (self) (apply (next self) args)))
                               self))
                             (args (apply (next self) args)))))
                        (λ (self) ((next self) n)))
                       self))
                     (args (apply (next self) args)))))
                next)
               count)))))))
     (define stutter
       (introspect
        (closed-cases
         (compose
          (λ (next)
            (λ (stutter)
              (((λ (next)
                  (λ (self)
                    (case-λ
                     ((n)
                      (((λ (next)
                          (λ (self)
                            (match-λ*
                             ((and args (list 'head))
                              (((λ (_) (λ (_) n))
                                (λ (self) (apply (next self) args)))
                               self))
                             (args (apply (next self) args)))))
                        (λ (self) ((next self) n)))
                       self))
                     (args (apply (next self) args)))))
                next)
               stutter)))
          (λ (next)
            (λ (stutter)
              (((λ (next)
                  (λ (self)
                    (case-λ
                     ((n)
                      (((λ (next)
                          (λ (self)
                            (match-λ*
                             ((and args (list 'tail))
                              (((λ (next)
                                  (λ (self)
                                    (match-λ*
                                     ((and args (list 'head))
                                      (((λ (_) (λ (_) n))
                                        (λ (self) (apply (next self) args)))
                                       self))
                                     (args (apply (next self) args)))))
                                (λ (self) (apply (next self) args)))
                               self))
                             (args (apply (next self) args)))))
                        (λ (self) ((next self) n)))
                       self))
                     (args (apply (next self) args)))))
                next)
               stutter)))
          (λ (next)
            (λ (stutter)
              (((λ (next)
                  (λ (self)
                    (case-λ
                     ((n)
                      (((λ (next)
                          (λ (self)
                            (match-λ*
                             ((and args (list 'tail))
                              (((λ (next)
                                  (λ (self)
                                    (match-λ*
                                     ((and args (list 'tail))
                                      (((λ (_) (λ (_) (stutter (+ n 1))))
                                        (λ (self) (apply (next self) args)))
                                       self))
                                     (args (apply (next self) args)))))
                                (λ (self) (apply (next self) args)))
                               self))
                             (args (apply (next self) args)))))
                        (λ (self) ((next self) n)))
                       self))
                     (args (apply (next self) args)))))
                next)
               stutter)))))))
     (define always
       (introspect
        (closed-cases
         (compose
          (λ (next)
            (λ (always)
              (((λ (next)
                  (λ (self)
                    (case-λ
                     ((x)
                      (((λ (next)
                          (λ (self)
                            (match-λ*
                             ((and args (list 'head))
                              (((λ (_) (λ (_) x))
                                (λ (self) (apply (next self) args)))
                               self))
                             (args (apply (next self) args)))))
                        (λ (self) ((next self) x)))
                       self))
                     (args (apply (next self) args)))))
                next)
               always)))
          (λ (next)
            (λ (always)
              (((λ (next)
                  (λ (self)
                    (case-λ
                     ((x)
                      (((λ (next)
                          (λ (self)
                            (match-λ*
                             ((and args (list 'tail))
                              (((λ (_) (λ (_) (always x)))
                                (λ (self) (apply (next self) args)))
                               self))
                             (args (apply (next self) args)))))
                        (λ (self) ((next self) x)))
                       self))
                     (args (apply (next self) args)))))
                next)
               always)))))))
     (define maps
       (introspect
        (closed-cases
         (compose
          (λ (next)
            (λ (maps)
              (((λ (next)
                  (λ (self)
                    (case-λ
                     ((f xs)
                      (((λ (next)
                          (λ (self)
                            (match-λ*
                             ((and args (list 'head))
                              (((λ (_) (λ (_) (f (xs 'head))))
                                (λ (self) (apply (next self) args)))
                               self))
                             (args (apply (next self) args)))))
                        (λ (self) ((next self) f xs)))
                       self))
                     (args (apply (next self) args)))))
                next)
               maps)))
          (λ (next)
            (λ (maps)
              (((λ (next)
                  (λ (self)
                    (case-λ
                     ((f xs)
                      (((λ (next)
                          (λ (self)
                            (match-λ*
                             ((and args (list 'tail))
                              (((λ (_) (λ (_) (maps f (xs 'tail))))
                                (λ (self) (apply (next self) args)))
                               self))
                             (args (apply (next self) args)))))
                        (λ (self) ((next self) f xs)))
                       self))
                     (args (apply (next self) args)))))
                next)
               maps)))))))
     (define iterate
       (introspect
        (closed-cases
         (compose
          (λ (next)
            (λ (iterate)
              (((λ (next)
                  (λ (self)
                    (case-λ
                     ((f x)
                      (((λ (next)
                          (λ (self)
                            (match-λ*
                             ((and args (list 'head))
                              (((λ (_) (λ (_) x))
                                (λ (self) (apply (next self) args)))
                               self))
                             (args (apply (next self) args)))))
                        (λ (self) ((next self) f x)))
                       self))
                     (args (apply (next self) args)))))
                next)
               iterate)))
          (λ (next)
            (λ (iterate)
              (((λ (next)
                  (λ (self)
                    (case-λ
                     ((f x)
                      (((λ (next)
                          (λ (self)
                            (match-λ*
                             ((and args (list 'tail))
                              (((λ (_) (λ (_) (iterate f (f x))))
                                (λ (self) (apply (next self) args)))
                               self))
                             (args (apply (next self) args)))))
                        (λ (self) ((next self) f x)))
                       self))
                     (args (apply (next self) args)))))
                next)
               iterate)))))))
     (define zigzag
       (introspect
        (closed-cases
         (compose
          (λ (next)
            (λ (zigzag)
              (((λ (next)
                  (λ (self)
                    (case-λ
                     ((xs ys)
                      (((λ (next)
                          (λ (self)
                            (match-λ*
                             ((and args (list 'head))
                              (((λ (_) (λ (_) (xs 'head)))
                                (λ (self) (apply (next self) args)))
                               self))
                             (args (apply (next self) args)))))
                        (λ (self) ((next self) xs ys)))
                       self))
                     (args (apply (next self) args)))))
                next)
               zigzag)))
          (λ (next)
            (λ (zigzag)
              (((λ (next)
                  (λ (self)
                    (case-λ
                     ((xs ys)
                      (((λ (next)
                          (λ (self)
                            (match-λ*
                             ((and args (list 'tail))
                              (((λ (next)
                                  (λ (self)
                                    (match-λ*
                                     ((and args (list 'head))
                                      (((λ (_) (λ (_) (ys 'head)))
                                        (λ (self) (apply (next self) args)))
                                       self))
                                     (args (apply (next self) args)))))
                                (λ (self) (apply (next self) args)))
                               self))
                             (args (apply (next self) args)))))
                        (λ (self) ((next self) xs ys)))
                       self))
                     (args (apply (next self) args)))))
                next)
               zigzag)))
          (λ (next)
            (λ (zigzag)
              (((λ (next)
                  (λ (self)
                    (case-λ
                     ((xs ys)
                      (((λ (next)
                          (λ (self)
                            (match-λ*
                             ((and args (list 'tail))
                              (((λ (next)
                                  (λ (self)
                                    (match-λ*
                                     ((and args (list 'tail))
                                      (((λ (_)
                                          (λ (_) (zigzag (xs 'tail) (ys 'tail))))
                                        (λ (self) (apply (next self) args)))
                                       self))
                                     (args (apply (next self) args)))))
                                (λ (self) (apply (next self) args)))
                               self))
                             (args (apply (next self) args)))))
                        (λ (self) ((next self) xs ys)))
                       self))
                     (args (apply (next self) args)))))
                next)
               zigzag)))))))
     (define evens
       (introspect
        (closed-cases
         (compose
          (λ (next)
            (λ (evens)
              (((λ (next)
                  (λ (self)
                    (case-λ
                     ((xs)
                      (((λ (next)
                          (λ (self)
                            (match-λ*
                             ((and args (list 'head))
                              (((λ (_) (λ (_) (xs 'head)))
                                (λ (self) (apply (next self) args)))
                               self))
                             (args (apply (next self) args)))))
                        (λ (self) ((next self) xs)))
                       self))
                     (args (apply (next self) args)))))
                next)
               evens)))
          (λ (next)
            (λ (evens)
              (((λ (next)
                  (λ (self)
                    (case-λ
                     ((xs)
                      (((λ (next)
                          (λ (self)
                            (match-λ*
                             ((and args (list 'tail))
                              (((λ (_) (λ (_) (odds (xs 'tail))))
                                (λ (self) (apply (next self) args)))
                               self))
                             (args (apply (next self) args)))))
                        (λ (self) ((next self) xs)))
                       self))
                     (args (apply (next self) args)))))
                next)
               evens)))))))
     (define (odds xs) (evens (xs 'tail)))]
    [arith
     (define expr?
       (introspect
        (closed-cases
         (compose
          (λ (next)
            (λ (expr?)
              (((λ (next)
                  (λ (self)
                    (case-λ
                     ((n)
                      (((λ (next)
                          (λ (self)
                            (if (number? n)
                                (((λ (_) (λ (_) true)) next) self)
                                (next self))))
                        (λ (self) ((next self) n)))
                       self))
                     (args (apply (next self) args)))))
                next)
               expr?)))
          (λ (next)
            (λ (expr?)
              (((λ (next)
                  (λ (self)
                    (match-λ*
                     ((and args (list `(add ,l ,r)))
                      (((λ (_) (λ (_) (and (expr? l) (expr? r))))
                        (λ (self) (apply (next self) args)))
                       self))
                     (args (apply (next self) args)))))
                next)
               expr?)))
          (λ (next)
            (λ (expr?)
              (((λ (next)
                  (λ (self)
                    (case-λ
                     ((_) (((λ (_) (λ (_) false)) (λ (self) ((next self) _))) self))
                     (args (apply (next self) args)))))
                next)
               expr?)))))))
     (define eval
       (introspect
        (closed-cases
         (compose
          (λ (next)
            (λ (eval)
              (((λ (next)
                  (λ (self)
                    (case-λ
                     ((n)
                      (((λ (next)
                          (λ (self)
                            (if (number? n)
                                (((λ (_) (λ (_) n)) next) self)
                                (next self))))
                        (λ (self) ((next self) n)))
                       self))
                     (args (apply (next self) args)))))
                next)
               eval)))
          (λ (next)
            (λ (eval)
              (((λ (next)
                  (λ (self)
                    (match-λ*
                     ((and args (list `(add ,l ,r)))
                      (((λ (_) (λ (_) (+ (eval l) (eval r))))
                        (λ (self) (apply (next self) args)))
                       self))
                     (args (apply (next self) args)))))
                next)
               eval)))))))
     (define list-nums
       (introspect
        (closed-cases
         (compose
          (λ (next)
            (λ (list-nums)
              (((λ (next)
                  (λ (self)
                    (case-λ
                     ((n)
                      (((λ (next)
                          (λ (self)
                            (if (number? n)
                                (((λ (_) (λ (_) (list n))) next) self)
                                (next self))))
                        (λ (self) ((next self) n)))
                       self))
                     (args (apply (next self) args)))))
                next)
               list-nums)))
          (λ (next)
            (λ (list-nums)
              (((λ (next)
                  (λ (self)
                    (match-λ*
                     ((and args (list `(add ,l ,r)))
                      (((λ (_) (λ (_) (append (list-nums l) (list-nums r))))
                        (λ (self) (apply (next self) args)))
                       self))
                     (args (apply (next self) args)))))
                next)
               list-nums)))))))]
    [arith-ext
     (define list-nums*
       (plug
        ((default-superclass)
         (compose
          (λ (next)
            (λ (list-nums*)
              (((λ (next)
                  (λ (self)
                    (case-λ
                     ((n)
                      (((λ (next)
                          (λ (self)
                            (if (number? n)
                                (((λ (_) (λ (_) (list n))) next) self)
                                (next self))))
                        (λ (self) ((next self) n)))
                       self))
                     (args (apply (next self) args)))))
                next)
               list-nums*)))
          (λ (next)
            (λ (list-nums*)
              (((λ (next)
                  (λ (self)
                    (match-λ*
                     ((and args (list `(add ,l ,r)))
                      (((λ (_) (λ (_) (append (list-nums* l) (list-nums* r))))
                        (λ (self) (apply (next self) args)))
                       self))
                     (args (apply (next self) args)))))
                next)
               list-nums*)))))))
     (define eval-num
       (plug
        ((default-superclass)
         (compose
          (λ (next)
            (λ (eval-num)
              (((λ (next)
                  (λ (self)
                    (case-λ
                     ((n)
                      (((λ (next)
                          (λ (self)
                            (if (number? n)
                                (((λ (_) (λ (_) n)) next) self)
                                (next self))))
                        (λ (self) ((next self) n)))
                       self))
                     (args (apply (next self) args)))))
                next)
               eval-num)))))))
     (define eval-add
       (plug
        ((default-superclass)
         (compose
          (λ (next)
            (λ (eval-add)
              (((λ (next)
                  (λ (self)
                    (match-λ*
                     ((and args (list `(add ,l ,r)))
                      (((λ (_) (λ (_) (+ (eval-add l) (eval-add r))))
                        (λ (self) (apply (next self) args)))
                       self))
                     (args (apply (next self) args)))))
                next)
               eval-add)))))))
     (define eval* (eval-num 'compose eval-add))
     (define eval-mul
       (plug
        ((default-superclass)
         (compose
          (λ (next)
            (λ (eval-mul)
              (((λ (next)
                  (λ (self)
                    (match-λ*
                     ((and args (list `(mul ,l ,r)))
                      (((λ (_) (λ (_) (* (eval-mul l) (eval-mul r))))
                        (λ (self) (apply (next self) args)))
                       self))
                     (args (apply (next self) args)))))
                next)
               eval-mul)))))))
     (define list-mul
       (plug
        ((default-superclass)
         (compose
          (λ (next)
            (λ (list-mul)
              (((λ (next)
                  (λ (self)
                    (match-λ*
                     ((and args (list `(mul ,l ,r)))
                      (((λ (_) (λ (_) (append (list-mul l) (list-mul r))))
                        (λ (self) (apply (next self) args)))
                       self))
                     (args (apply (next self) args)))))
                next)
               list-mul)))))))
     (define eval-arith (eval* 'compose eval-mul))
     (define list-nums-arith (list-nums* 'compose list-mul))
     (define eval-sub
       (plug
        ((default-superclass)
         (compose
          (λ (next)
            (λ (self)
              (((λ (next)
                  (λ (self)
                    (match-λ*
                     ((and args (list `(sub ,l ,r)))
                      (((λ (_) (λ (_) (- (self l) (self r))))
                        (λ (self) (apply (next self) args)))
                       self))
                     (args (apply (next self) args)))))
                next)
               self)))))))
     (define list-sub
       (plug
        ((default-superclass)
         (compose
          (λ (next)
            (λ (self)
              (((λ (next)
                  (λ (self)
                    (match-λ*
                     ((and args (list `(sub ,l ,r)))
                      (((λ (_) (λ (_) (append (self l) (self r))))
                        (λ (self) (apply (next self) args)))
                       self))
                     (args (apply (next self) args)))))
                next)
               self)))))))
     (define eval-arith+sub (eval-arith 'compose eval-sub))
     (define list-nums-arith+sub (list-nums-arith 'compose list-sub))]
    [algebra
     (define eval-var
       (plug
        ((default-superclass)
         (compose
          (λ (next)
            (λ (eval-var)
              (((λ (next)
                  (λ (self)
                    (match-λ*
                     ((and args (list env `(var ,x)))
                      (((λ (_) (λ (_) (dict-ref env x)))
                        (λ (self) (apply (next self) args)))
                       self))
                     (args (apply (next self) args)))))
                next)
               eval-var)))))))
     (define (with-environment eval-ext)
       (plug
        ((default-superclass)
         (compose
          (λ (next)
            (λ (self)
              (((λ (next)
                  (λ (self)
                    (case-λ
                     ((env expr)
                      (((with-self
                            (introspect
                             ((compose
                               (λ (next)
                                 (λ (self)
                                   (case-λ
                                    ((sub-expr)
                                     (((λ (_) (λ (_) (self env sub-expr)))
                                       (λ (self) ((next self) sub-expr)))
                                      self))
                                    (args (apply (next self) args))))))
                              (λ (_) self)))
                          (λ (next)
                            (λ (self)
                              (((eval-ext (λ (self) (λ _ (next self)))) self)
                               expr))))
                        (λ (self) ((next self) env expr)))
                       self))
                     (args (apply (next self) args)))))
                next)
               self)))))))
     (define eval-alg ((with-environment (eval-arith 'unplug)) 'compose eval-var))
     (define (fix-environment evaluator-ext env)
       (plug
        ((default-superclass)
         (compose
          (λ (next)
            (λ (self)
              (case-λ
               ((expr)
                (((λ (next)
                    (λ (self)
                      (((evaluator-ext (λ (self) (λ _ (next self)))) self)
                       env
                       expr)))
                  (λ (self) ((next self) expr)))
                 self))
               (args (apply (next self) args)))))))))
     (define eval-alg*
       (plug
        ((default-superclass)
         (compose
          (λ (next)
            (λ (self)
              (case-λ
               ((env expr)
                (((λ (_)
                    (λ (_)
                      (((fix-environment (eval-var 'unplug) env)
                        'compose
                        eval-arith)
                       expr)))
                  (λ (self) ((next self) env expr)))
                 self))
               (args (apply (next self) args)))))))))]
    [constant-fold
     (define eval-add-safe
       (plug
        ((default-superclass)
         (compose
          (λ (next)
            (λ (self)
              (((λ (next)
                  (λ (self)
                    (match-λ*
                     ((and args (list `(add ,l ,r)))
                      (((λ (_) (λ (_) (self 'add (self l) (self r))))
                        (λ (self) (apply (next self) args)))
                       self))
                     (args (apply (next self) args)))))
                next)
               self)))
          (λ (next)
            (λ (self)
              (((λ (next)
                  (λ (self)
                    (match-λ*
                     ((and args (list 'add x y))
                      (((λ (next)
                          (λ (self)
                            (if (and (number? x) (number? y))
                                (((λ (_) (λ (_) (+ x y))) next) self)
                                (next self))))
                        (λ (self) (apply (next self) args)))
                       self))
                     (args (apply (next self) args)))))
                next)
               self)))))))
     (define eval-mul-safe
       (plug
        ((default-superclass)
         (compose
          (λ (next)
            (λ (self)
              (((λ (next)
                  (λ (self)
                    (match-λ*
                     ((and args (list `(mul ,l ,r)))
                      (((λ (_) (λ (_) (self 'mul (self l) (self r))))
                        (λ (self) (apply (next self) args)))
                       self))
                     (args (apply (next self) args)))))
                next)
               self)))
          (λ (next)
            (λ (self)
              (((λ (next)
                  (λ (self)
                    (match-λ*
                     ((and args (list 'mul x y))
                      (((λ (next)
                          (λ (self)
                            (if (and (number? x) (number? y))
                                (((λ (_) (λ (_) (* x y))) next) self)
                                (next self))))
                        (λ (self) (apply (next self) args)))
                       self))
                     (args (apply (next self) args)))))
                next)
               self)))))))
     (define eval-sub-safe
       (plug
        ((default-superclass)
         (compose
          (λ (next)
            (λ (self)
              (((λ (next)
                  (λ (self)
                    (match-λ*
                     ((and args (list `(sub ,l ,r)))
                      (((λ (_) (λ (_) (self 'sub (self l) (self r))))
                        (λ (self) (apply (next self) args)))
                       self))
                     (args (apply (next self) args)))))
                next)
               self)))
          (λ (next)
            (λ (self)
              (((λ (next)
                  (λ (self)
                    (match-λ*
                     ((and args (list 'sub x y))
                      (((λ (next)
                          (λ (self)
                            (if (and (number? x) (number? y))
                                (((λ (_) (λ (_) (- x y))) next) self)
                                (next self))))
                        (λ (self) (apply (next self) args)))
                       self))
                     (args (apply (next self) args)))))
                next)
               self)))))))
     (define eval-arith-safe
       (eval-num 'compose eval-add-safe eval-mul-safe eval-sub-safe))
     (define leave-variables
       (plug
        ((default-superclass)
         (compose
          (λ (next)
            (λ (leave-variables)
              (((λ (next)
                  (λ (self)
                    (match-λ*
                     ((and args (list `(var ,x)))
                      (((λ (_) (λ (_) `(var ,x)))
                        (λ (self) (apply (next self) args)))
                       self))
                     (args (apply (next self) args)))))
                next)
               leave-variables)))))))
     (define reform-operations
       (plug
        ((default-superclass)
         (compose
          (λ (next)
            (λ (reform)
              (((λ (next)
                  (λ (self)
                    (match-λ*
                     ((and args (list 'add l r))
                      (((λ (_) (λ (_) (list 'add l r)))
                        (λ (self) (apply (next self) args)))
                       self))
                     (args (apply (next self) args)))))
                next)
               reform)))
          (λ (next)
            (λ (reform)
              (((λ (next)
                  (λ (self)
                    (match-λ*
                     ((and args (list 'mul l r))
                      (((λ (_) (λ (_) (list 'mul l r)))
                        (λ (self) (apply (next self) args)))
                       self))
                     (args (apply (next self) args)))))
                next)
               reform)))
          (λ (next)
            (λ (reform)
              (((λ (next)
                  (λ (self)
                    (match-λ*
                     ((and args (list 'sub l r))
                      (((λ (_) (λ (_) (list 'sub l r)))
                        (λ (self) (apply (next self) args)))
                       self))
                     (args (apply (next self) args)))))
                next)
               reform)))))))
     (define constant-fold
       (eval-arith-safe 'compose leave-variables reform-operations))]))

(define copat-rewrite
  '([streams
     (define takes
       (introspect
        ((λ (next)
           (λ (takes)
             (match-λ*
              ((and args (list s 0)) null)
              (args (apply (next takes) args)))))
         ((λ (next)
            (λ (takes)
              (match-λ*
               ((and args (list s 1)) (list (s 'head)))
               (args (apply (next takes) args)))))
          (λ (takes)
            (case-λ
             ((s n) (cons (s 'head) (takes (s 'tail) (- n 1))))
             (args (apply (empty-template takes) args))))))))
     (define drops
       (introspect
        ((λ (next)
           (λ (drops)
             (match-λ* ((and args (list s 0)) s) (args (apply (next drops) args)))))
         (λ (drops)
           (case-λ
            ((s n) (drops (s 'tail) (- n 1)))
            (args (apply (empty-template drops) args)))))))
     (define zeroes
       (introspect
        ((λ (next)
           (λ (zeroes)
             (match-λ*
              ((and args (list 'head)) 0)
              (args (apply (next zeroes) args)))))
         (λ (zeroes)
           (match-λ*
            ((and args (list 'tail)) zeroes)
            (args (apply (empty-template zeroes) args)))))))
     (define count
       (introspect
        ((λ (next)
           (λ (count)
             (case-λ
              ((n)
               (match-λ*
                ((and args (list 'head)) n)
                (args (apply ((next count) n) args))))
              (args (apply (next count) args)))))
         (λ (count)
           (case-λ
            ((n)
             (match-λ*
              ((and args (list 'tail)) (count (+ n 1)))
              (args (apply ((empty-template count) n) args))))
            (args (apply (empty-template count) args)))))))
     (define stutter
       (introspect
        ((λ (next)
           (λ (stutter)
             (case-λ
              ((n)
               (match-λ*
                ((and args (list 'head)) n)
                (args (apply ((next stutter) n) args))))
              (args (apply (next stutter) args)))))
         ((λ (next)
            (λ (stutter)
              (case-λ
               ((n)
                (match-λ*
                 ((and args (list 'tail))
                  (match-λ*
                   ((and args (list 'head)) n)
                   (args (apply (apply ((next stutter) n) args) args))))
                 (args (apply ((next stutter) n) args))))
               (args (apply (next stutter) args)))))
          (λ (stutter)
            (case-λ
             ((n)
              (match-λ*
               ((and args (list 'tail))
                (match-λ*
                 ((and args (list 'tail)) (stutter (+ n 1)))
                 (args (apply (apply ((empty-template stutter) n) args) args))))
               (args (apply ((empty-template stutter) n) args))))
             (args (apply (empty-template stutter) args))))))))
     (define always
       (introspect
        ((λ (next)
           (λ (always)
             (case-λ
              ((x)
               (match-λ*
                ((and args (list 'head)) x)
                (args (apply ((next always) x) args))))
              (args (apply (next always) args)))))
         (λ (always)
           (case-λ
            ((x)
             (match-λ*
              ((and args (list 'tail)) (always x))
              (args (apply ((empty-template always) x) args))))
            (args (apply (empty-template always) args)))))))
     (define maps
       (introspect
        ((λ (next)
           (λ (maps)
             (case-λ
              ((f xs)
               (match-λ*
                ((and args (list 'head)) (f (xs 'head)))
                (args (apply ((next maps) f xs) args))))
              (args (apply (next maps) args)))))
         (λ (maps)
           (case-λ
            ((f xs)
             (match-λ*
              ((and args (list 'tail)) (maps f (xs 'tail)))
              (args (apply ((empty-template maps) f xs) args))))
            (args (apply (empty-template maps) args)))))))
     (define iterate
       (introspect
        ((λ (next)
           (λ (iterate)
             (case-λ
              ((f x)
               (match-λ*
                ((and args (list 'head)) x)
                (args (apply ((next iterate) f x) args))))
              (args (apply (next iterate) args)))))
         (λ (iterate)
           (case-λ
            ((f x)
             (match-λ*
              ((and args (list 'tail)) (iterate f (f x)))
              (args (apply ((empty-template iterate) f x) args))))
            (args (apply (empty-template iterate) args)))))))
     (define zigzag
       (introspect
        ((λ (next)
           (λ (zigzag)
             (case-λ
              ((xs ys)
               (match-λ*
                ((and args (list 'head)) (xs 'head))
                (args (apply ((next zigzag) xs ys) args))))
              (args (apply (next zigzag) args)))))
         ((λ (next)
            (λ (zigzag)
              (case-λ
               ((xs ys)
                (match-λ*
                 ((and args (list 'tail))
                  (match-λ*
                   ((and args (list 'head)) (ys 'head))
                   (args (apply (apply ((next zigzag) xs ys) args) args))))
                 (args (apply ((next zigzag) xs ys) args))))
               (args (apply (next zigzag) args)))))
          (λ (zigzag)
            (case-λ
             ((xs ys)
              (match-λ*
               ((and args (list 'tail))
                (match-λ*
                 ((and args (list 'tail)) (zigzag (xs 'tail) (ys 'tail)))
                 (args (apply (apply ((empty-template zigzag) xs ys) args) args))))
               (args (apply ((empty-template zigzag) xs ys) args))))
             (args (apply (empty-template zigzag) args))))))))
     (define evens
       (introspect
        ((λ (next)
           (λ (evens)
             (case-λ
              ((xs)
               (match-λ*
                ((and args (list 'head)) (xs 'head))
                (args (apply ((next evens) xs) args))))
              (args (apply (next evens) args)))))
         (λ (evens)
           (case-λ
            ((xs)
             (match-λ*
              ((and args (list 'tail)) (odds (xs 'tail)))
              (args (apply ((empty-template evens) xs) args))))
            (args (apply (empty-template evens) args)))))))
     (define (odds xs) (evens (xs 'tail)))]
    [arith
     (define expr?
       (introspect
        ((λ (next)
           (λ (expr?)
             (case-λ
              ((n) (if (number? n) true ((next expr?) n)))
              (args (apply (next expr?) args)))))
         ((λ (next)
            (λ (expr?)
              (match-λ*
               ((and args (list `(add ,l ,r))) (and (expr? l) (expr? r)))
               (args (apply (next expr?) args)))))
          (λ (expr?)
            (case-λ ((_) false) (args (apply (empty-template expr?) args))))))))
     (define eval
       (introspect
        ((λ (next)
           (λ (eval)
             (case-λ
              ((n) (if (number? n) n ((next eval) n)))
              (args (apply (next eval) args)))))
         (λ (eval)
           (match-λ*
            ((and args (list `(add ,l ,r))) (+ (eval l) (eval r)))
            (args (apply (empty-template eval) args)))))))
     (define list-nums
       (introspect
        ((λ (next)
           (λ (list-nums)
             (case-λ
              ((n) (if (number? n) (list n) ((next list-nums) n)))
              (args (apply (next list-nums) args)))))
         (λ (list-nums)
           (match-λ*
            ((and args (list `(add ,l ,r))) (append (list-nums l) (list-nums r)))
            (args (apply (empty-template list-nums) args)))))))
     ]
    [arith-ext
     (define list-nums*
       (plug
        ((default-object-modifier)
         (merge
          (λ (next)
            (λ (list-nums*)
              (case-λ
               ((n) (if (number? n) (list n) ((next list-nums*) n)))
               (args (apply (next list-nums*) args)))))
          (λ (next)
            (λ (list-nums*)
              (match-λ*
               ((and args (list `(add ,l ,r)))
                (append (list-nums* l) (list-nums* r)))
               (args (apply (next list-nums*) args)))))))))
     (define eval-num
       (plug
        ((default-object-modifier)
         (λ (next)
           (λ (eval-num)
             (case-λ
              ((n) (if (number? n) n ((next eval-num) n)))
              (args (apply (next eval-num) args))))))))
     (define eval-add
       (plug
        ((default-object-modifier)
         (λ (next)
           (λ (eval-add)
             (match-λ*
              ((and args (list `(add ,l ,r))) (+ (eval-add l) (eval-add r)))
              (args (apply (next eval-add) args))))))))
     (define eval* (eval-num 'compose eval-add))
     (define eval-mul
       (plug
        ((default-object-modifier)
         (λ (next)
           (λ (eval-mul)
             (match-λ*
              ((and args (list `(mul ,l ,r))) (* (eval-mul l) (eval-mul r)))
              (args (apply (next eval-mul) args))))))))
     (define list-mul
       (plug
        ((default-object-modifier)
         (λ (next)
           (λ (list-mul)
             (match-λ*
              ((and args (list `(mul ,l ,r))) (append (list-mul l) (list-mul r)))
              (args (apply (next list-mul) args))))))))
     (define eval-arith (eval* 'compose eval-mul))
     (define list-nums-arith (list-nums* 'compose list-mul))
     (define eval-sub
       (plug
        ((default-object-modifier)
         (λ (next)
           (λ (self)
             (match-λ*
              ((and args (list `(sub ,l ,r))) (- (self l) (self r)))
              (args (apply (next self) args))))))))
     (define list-sub
       (plug
        ((default-object-modifier)
         (λ (next)
           (λ (self)
             (match-λ*
              ((and args (list `(sub ,l ,r))) (append (self l) (self r)))
              (args (apply (next self) args))))))))
     (define eval-arith+sub (eval-arith 'compose eval-sub))
     (define list-nums-arith+sub (list-nums-arith 'compose list-sub))]
    [algebra
     (define eval-var
       (plug
        ((default-object-modifier)
         (λ (next)
           (λ (eval-var)
             (match-λ*
              ((and args (list env `(var ,x))) (dict-ref env x))
              (args (apply (next eval-var) args))))))))
     (define (with-environment eval-ext)
       (plug
        ((default-object-modifier)
         (λ (next)
           (λ (self)
             (case-λ
              ((env expr)
               (((with-self
                     (introspect
                      ((λ (next)
                         (λ (self)
                           (case-λ
                            ((sub-expr) (self env sub-expr))
                            (args (apply (next self) args)))))
                       (λ (_) self)))
                   (λ (next)
                     (λ (self)
                       (((eval-ext (λ (self) (λ _ (next self)))) self) expr))))
                 (λ (self) ((next self) env expr)))
                self))
              (args (apply (next self) args))))))))
     (define eval-alg ((with-environment (eval-arith 'unplug)) 'compose eval-var))
     (define (fix-environment evaluator-ext env)
       (plug
        ((default-object-modifier)
         (λ (next)
           (λ (self)
             (case-λ
              ((expr)
               (((λ (next)
                   (λ (self)
                     (((evaluator-ext (λ (self) (λ _ (next self)))) self)
                      env
                      expr)))
                 (λ (self) ((next self) expr)))
                self))
              (args (apply (next self) args))))))))
     (define eval-alg*
       (plug
        ((default-object-modifier)
         (λ (next)
           (λ (self)
             (case-λ
              ((env expr)
               (((fix-environment (eval-var 'unplug) env) 'compose eval-arith)
                expr))
              (args (apply (next self) args))))))))]
    [constant-fold
     (define eval-add-safe
       (plug
        ((default-object-modifier)
         (merge
          (λ (next)
            (λ (self)
              (match-λ*
               ((and args (list `(add ,l ,r))) (self 'add (self l) (self r)))
               (args (apply (next self) args)))))
          (λ (next)
            (λ (self)
              (match-λ*
               ((and args (list 'add x y))
                (if (and (number? x) (number? y)) (+ x y) (apply (next self) args)))
               (args (apply (next self) args)))))))))
     (define eval-mul-safe
       (plug
        ((default-object-modifier)
         (merge
          (λ (next)
            (λ (self)
              (match-λ*
               ((and args (list `(mul ,l ,r))) (self 'mul (self l) (self r)))
               (args (apply (next self) args)))))
          (λ (next)
            (λ (self)
              (match-λ*
               ((and args (list 'mul x y))
                (if (and (number? x) (number? y)) (* x y) (apply (next self) args)))
               (args (apply (next self) args)))))))))
     (define eval-sub-safe
       (plug
        ((default-object-modifier)
         (merge
          (λ (next)
            (λ (self)
              (match-λ*
               ((and args (list `(sub ,l ,r))) (self 'sub (self l) (self r)))
               (args (apply (next self) args)))))
          (λ (next)
            (λ (self)
              (match-λ*
               ((and args (list 'sub x y))
                (if (and (number? x) (number? y)) (- x y) (apply (next self) args)))
               (args (apply (next self) args)))))))))
     (define eval-arith-safe
       (eval-num 'compose eval-add-safe eval-mul-safe eval-sub-safe))
     (define leave-variables
       (plug
        ((default-object-modifier)
         (λ (next)
           (λ (leave-variables)
             (match-λ*
              ((and args (list `(var ,x))) `(var ,x))
              (args (apply (next leave-variables) args))))))))
     (define reform-operations
       (plug
        ((default-object-modifier)
         (merge
          (λ (next)
            (λ (reform)
              (match-λ*
               ((and args (list 'add l r)) (list 'add l r))
               (args (apply (next reform) args)))))
          (λ (next)
            (λ (reform)
              (match-λ*
               ((and args (list 'mul l r)) (list 'mul l r))
               (args (apply (next reform) args)))))
          (λ (next)
            (λ (reform)
              (match-λ*
               ((and args (list 'sub l r)) (list 'sub l r))
               (args (apply (next reform) args)))))))))
     (define constant-fold
       (eval-arith-safe 'compose leave-variables reform-operations))]))