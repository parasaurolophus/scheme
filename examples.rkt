#lang racket/base

; see https://github.com/parasaurolophus/fifo
(require fifo)

(provide !
         fibonacci
         run-tasks
         schedule-task!
         task-yield)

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

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
; run-tasks, schedule-task!, task-yield

; FIFO queue of tasks to run.
;
; See run-tasks schedule-task
(define task-queue (make-fifo))

; Continuation to invoke in order to yield to the next queued task.
;
; See run-tasks schedule-task task-yield
(define next-task (void))

; Run each task in the FIFO queue in turn until the queue is empty.
;
; Sets next-task at the start of each iteration for use by task-yield.
;
; See schedule-task! task-yield
(define (run-tasks . tasks)
  (for-each schedule-task! tasks)
  (let loop ((result (void)))
    (call/cc
      (lambda (continue)
        (set! next-task continue)))
    (if (fifo-empty? task-queue)
        result
        (loop ((fifo-pop! task-queue))))))

; Insert the given task at the end of the FIFO queue.
;
; See run-tasks task-yield
(define (schedule-task! task)
  (fifo-push! task-queue task))

; Schedule a new task to resume this one then invoke the next-task continuation.
;
; See run-tasks schedule-task!
(define (task-yield)
  (call/cc
    (lambda (resume)
      (schedule-task! (lambda () (resume (void))))
      (next-task (void)))))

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
      (loop (+ n 1) (cdr expected))))

  (let ((counts (make-hash)))

    (define (make-test-task label n)
      (lambda ()
        (let loop ((count 0))
          (cond ((< count n)
                 (hash-update! counts label add1 0)
                 (task-yield)
                 (loop (+ count 1)))
                (else
                  (list label count))))))

    (schedule-task! (make-test-task 'a 4))
    (schedule-task! (make-test-task 'b 8))
    (schedule-task! (make-test-task 'c 6))
    (check-= (fifo-length task-queue) 3 0)
    (check-equal? (run-tasks) '(b 8))
    (check-true (fifo-empty? task-queue))
    (check-= (hash-ref counts 'a) 4 0)
    (check-= (hash-ref counts 'b) 8 0)
    (check-= (hash-ref counts 'c) 6 0)))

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
      (loop (+ n 1))))

  (newline)

  (define (make-example-task label n)
    (lambda ()
      (let loop ((count 0))
        (cond ((< count n)
               (printf "~a ~a~n" label count)
               (task-yield)
               (loop (+ count 1)))
              (else
                (list label count))))))

  (displayln
    (run-tasks (make-example-task 'a 2)
               (make-example-task 'b 4)
               (make-example-task 'c 3))))