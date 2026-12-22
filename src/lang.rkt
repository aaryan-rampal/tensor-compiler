#lang racket
(require rackunit)

; e ::= symbol
;    | (+ e e)
;    | (* e e)

(struct r-tensor (shape data) #:transparent)
(struct r-var (name) #:transparent)
(struct r-add (lhs rhs) #:transparent)
(struct r-sub (lhs rhs) #:transparent)
(struct r-mul (lhs rhs) #:transparent)

(define (parse sexp)
  (match sexp
    [`,n
     #:when (symbol? n)
     (r-var n)]
    [`{+ ,lhs ,rhs} (r-add (parse lhs) (parse rhs))]
    [`{- ,lhs ,rhs} (r-sub (parse lhs) (parse rhs))]
    [`{* ,lhs ,rhs} (r-mul (parse lhs) (parse rhs))]
    [_ (error 'parse "invalid syntax: ~a" sexp)]))

(define varA (r-var 'A))
(define varB (r-var 'B))
(define varC (r-var 'C))

(check-equal? (parse 'A) varA)
(check-equal? (parse '(+ A B)) (r-add varA varB))
(check-equal? (parse '(+ (* A B) (+ B C)))
              (r-add (r-mul varA varB) (r-add varB varC)))


(define (check-shapes expr shape-env)
  (local [(define (equal-shape? a b)
            (equal=? (hash-ref ))))
    (define (fn-for-t expr shape-env)
            (match expr
              [`{r-var ,n} (hash-ref shape-env n)]
              [`{r-add ,lhs ,rhs} (if (equal-shape? (check-shapes lhs shape-env)
              (check-shapes rhs shape-env)
              ())
              [`{r-sub ,lhs ,rhs} ()]
              [`{r-mul ,lhs ,rhs} ()]
              ))
          ]

    (fn-for-t expr shape-env)))

(define test-env (hash 'A '(2 3) 'B '(3 3)))
(check-equal? (check-shapes 'A test-env) '(2 3))
(check-equal? (check-shapes 'B test-env) '(3 3))
(check-exn exn:fail:contract:divide-by-zero?
           (check-shapes 'C test-env))
