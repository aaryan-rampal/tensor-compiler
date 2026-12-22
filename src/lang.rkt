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
    [`{+ ,lhs ,rhs} (r-add (parse lhs) (parse rhs))]
    [`{- ,lhs ,rhs} (r-sub (parse lhs) (parse rhs))]
    [`{* ,lhs ,rhs} (r-mul (parse lhs) (parse rhs))]
    ; TODO: added this in end to avoid it catching other cases
    ; maybe is better way to define when clauses?
    [`,n (r-var n)]
    [_ (error 'parse "invalid syntax: ~a" sexp)]))

(define varA (r-var 'A))
(define varB (r-var 'B))
(define varC (r-var 'C))

(check-equal? (parse 'A) varA)
(check-equal? (parse '(+ A B)) (r-add varA varB))
(check-equal? (parse '(+ (* A B) (+ B C)))
              (r-add (r-mul varA varB) (r-add varB varC)))
