#lang racket
(require rackunit)

; e ::= symbol
;    | (+ e e)
;    | (- e e)
;    | (* e e)

(struct r-tensor (shape data) #:transparent)
(struct r-var (name) #:transparent)
(struct r-add (lhs rhs) #:transparent)
(struct r-sub (lhs rhs) #:transparent)
(struct r-mul (lhs rhs) #:transparent)

;; Expr is one of:
;; - (r-var Symbol)
;; - (r-add Expr Expr)
;; - (r-sub Expr Expr)
;; - (r-mul Expr Expr)
(define expr? (or/c r-var? r-add? r-sub? r-mul?))
(define shape? (listof nonnegative-integer?))

;; Signature: Any -> Expr or error
;; we accept any since we will return error if it's not a perfect SExp
(define/contract (parse sexp)
  (-> any/c expr?)
  ;; TODO: Since error gets raised and it doesn't necessarily get returned, we don't have to type it,
  ;; but would be good to do that later to have typed errors.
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
(define texpPlus (r-add varA varB))
(define texpCombined (r-add (r-mul varA varB) (r-add varB varC)))

(check-equal? (parse 'A) varA)
(check-equal? (parse '(+ A B)) texpPlus)
(check-equal? (parse '(+ (* A B) (+ B C))) texpCombined)

;; AST Shape-env -> Shape or error
(define/contract (check-shapes expr shape-env)
  (-> expr? hash? shape?)
  (match expr
    [(r-var n) #:when (hash-has-key? shape-env n) (hash-ref shape-env n)]
    [(or (r-add lhs rhs) (r-sub lhs rhs))
     (let* ([lhs_shape (check-shapes lhs shape-env)]
            [rhs_shape (check-shapes rhs shape-env)])
       (if (equal? lhs_shape rhs_shape)
           lhs_shape
           (error 'check-shapes "invalid shapes for addition")))]
    [(r-mul lhs rhs)
     (let* ([lhs_shape (check-shapes lhs shape-env)]
            [rhs_shape (check-shapes rhs shape-env)]
            [lhs_start (drop-right lhs_shape 2)]
            [rhs_start (drop-right rhs_shape 2)]
            [lhs_second_last (first (rest (reverse lhs_shape)))]
            [rhs_second_last (first (rest (reverse rhs_shape)))]
            [lhs_last (last lhs_shape)]
            [rhs_last (last rhs_shape)])
       ;; borrowing numpy.matmul rules here, need to check why it is so later TODO
       ;; If the last dimension of x1 is not the same size as the second-to-last dimension of x2.
       (if (equal? lhs_last rhs_second_last)
           (append
             (map max lhs_start rhs_start)
             (list lhs_second_last rhs_last))
           (error 'check-shapes "invalid shapes for multiplication")))]
    [_ (error 'parse "invalid syntax: ~a" expr)]))

(define test-env (hash 'A '(2 3) 'B '(3 3) 'D '(3 3)))

#|
- a plus b with equal shapes
- a minus b with equal shapes
- a plus b and a minus b with unequal shapes
  Check if they have a shape of zero. Zero I think is fine. It's just a bit redundant. We don't I
  don't know if you necessarily need to deal with that though.
|#


(check-equal? (check-shapes (parse 'A) test-env) '(2 3))
(check-equal? (check-shapes (parse 'B) test-env) '(3 3))
(check-exn exn:fail? (lambda () (check-shapes (parse 'C) test-env)))

(check-exn exn:fail? (lambda () (check-shapes (parse '(+ A B)) test-env)))
(check-exn exn:fail? (lambda () (check-shapes (parse '(- A B)) test-env)))
(check-equal? (check-shapes (parse '(+ B D)) test-env) '(3 3))
(check-equal? (check-shapes (parse '(- B D)) test-env) '(3 3))

(check-exn exn:fail? (lambda () (check-shapes texpCombined test-env)))
(check-equal? (check-shapes (parse '(* (* A B) (+ B D))) test-env) '(2 3))
(check-equal? (check-shapes (parse '(* A B)) test-env) '(2 3))
