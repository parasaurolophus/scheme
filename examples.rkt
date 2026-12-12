#lang racket/base

(provide ! fibonacci)

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
; ! (factorial function)
;
; Tail-recursive implementation of n!
;
;                /̅  a,                  if x <= 1
; let f(x, a) = {
;                \_ f(x - 1, x * a),    otherwise
; n! = f(n, 1)
;
; Return n! or raise an error if n is not numeric.
(define (! n)
  (let f ((x (floor (inexact->exact n)))
          (a 1))
    (if (<= x 1)
        a
        (f (- x 1) (* x a)))))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
; ficonacci
;
; Tail-recursive implementation of the Fibonacci function
;
;                       /̅  a0,                       if x < 1
; let fib(x, a0, a1) = {   a1,                       if x < 2
;                       \_ fib(x - 1, a1, a0 + a1),  otherwise
;
; fibanacci(n) = fib(n, 0, 1)
;
; Return fibonacci(n) or raise an exception if n is not numeric
(define (fibonacci n)
  (let fib ((x n)
            (a0 0)
            (a1 1))
    (cond ((< x 1) a0)
          ((< x 2) a1)
          (else (fib (- x 1) a1 (+ a0 a1))))))

; Unit tests
;
;     raco test examples.rkt
(module+ test

  (require rackunit)

  (check-exn exn:fail:contract? (lambda () (! 'a)))
  (check-= (! 8.9) 40320 0)

  (let loop ((n 0)
             (expected '(1 1 2 6 24 120 720 5040 40320 362880)))
    (unless (null? expected)
      (check-= (! n) (car expected) 0)
      (loop (+ n 1) (cdr expected))))

  (check-exn exn:fail:contract? (lambda () (fibonacci 'a)))
  (check-= (fibonacci 8.9) 21 0)

  (let loop ((n 0)
             (expected '(0 1 1 2 3 5 8 13 21 34)))
    (unless (null? expected)
      (check-= (fibonacci n) (car expected) 0)
      (loop (+ n 1) (cdr expected)))))

; Program entry point
;
;     racket examples.rkt
(module+ main

  (let loop ((n 0))
    (when (< n 10)
      (printf "~a! = ~a~n" n (! n))
      (loop (+ n 1))))

  (newline)

  (let loop ((n 0))
    (when (< n 10)
      (printf "fibonacci(~a) = ~a~n" n (fibonacci n))
      (loop (+ n 1)))))