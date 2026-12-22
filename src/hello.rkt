#lang racket
(require ffi/unsafe ffi/vector rackunit)

(define lib (ffi-lib (string->path "/Users/aaryanrampal/personal/tensor-compiler/src/libhello")))

(define fn
  (get-ffi-obj "vec_add" lib (_fun _f32vector _f32vector _f32vector _int -> _int)
               (lambda ()
                 (error 'lib
                        "installed lib does not provide \"vec_add\""))))

(define a (list->f32vector (list 1.0 2.0 3.0)))
(define b (list->f32vector (list 4.0 5.0 6.0)))
(define n (f32vector-length a))
(define out (make-f32vector n))

(fn a b out n)
(print (f32vector->list out))
()
(check-equal? '(5.0 7.0 9.0) (f32vector->list out))

