#lang racket/base

(provide !
         fifo-empty?
         fifo-length
         fifo-pop!
         fifo-push!
         make-fifo
         run-tasks
         schedule-task!
         task-yield)

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
; ! (factorial function)
;
; Tail-recursive implementation of n!
;
; n! = f(n, 1)
;                  /̅  a,                  if x <= 1
; where f(x, a) = {
;                  \_ f(x - 1, x * a),    otherwise
;
; Return n! or raise an error if n is not numeric.
(define (! n)
  (let f ((x n)
          (a 1))
    (if (<= x 1)
        a
        (f (- x 1) (* x a)))))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
; fifo-empty? fifo-length fifo-pop! fifo-push! make-fifo

; Return #t if the given FIFO queue is empty, #f otherwise.
;
; See make-fifo
(define (fifo-empty? fifo)
  (null? (vector-ref fifo 0)))

; Return the number of elements in the given FIFO queue.
(define (fifo-length fifo)
  (let loop ((ml (vector-ref fifo 0))
             (count 0))
    (if (mpair? ml)
        (loop (mcdr ml) (+ count 1))
        count)))

; Remove and return the first element from the given fifo or #<void> if the fifo
; is empty.
(define (fifo-pop! fifo)
  (define head (vector-ref fifo 0))
  (when (mpair? head)
    (define element (mcar head))
    (vector-set! fifo 0 (mcdr head))
    (unless (mpair? (vector-ref fifo 0))
      (vector-set! fifo 1 '()))
    element))

; Add the given element to the end of the given fifo.
(define (fifo-push! fifo element)
  (define tail (vector-ref fifo 1))
  (define entry (mcons element '()))
  (cond
    [(mpair? tail)
     (set-mcdr! tail entry)
     (vector-set! fifo 1 (mcdr (vector-ref fifo 1)))]
    [else
     (vector-set! fifo 0 entry)
     (vector-set! fifo 1 entry)]))

; Create and return a new fifo initially containing the given elements, if any.
(define (make-fifo . elements)
  (define fifo (vector '() '()))
  (for-each (lambda (element) (fifo-push! fifo element)) elements)
  fifo)

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
; run-tasks schedule-task! task-yield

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

  (check-= (! 4) 24 0)

  (let ((fifo (make-fifo 0 1 2)))

    (check-= (fifo-length fifo) 3 0)
    (check-= (fifo-pop! fifo) 0 0)
    (check-= (fifo-pop! fifo) 1 0)
    (check-= (fifo-pop! fifo) 2 0)
    (check-= (fifo-length fifo) 0 0)
    (fifo-push! fifo 42)
    (check-= (fifo-length fifo) 1 0)
    (check-= (fifo-pop! fifo) 42 0)
    (check-= (fifo-length fifo) 0 0))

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

  (printf "100! = ~a~n" (! 100))

  (define (make-example-task label n)
    (lambda ()
      (let loop ((count 0))
        (cond ((< count n)
               (printf "~a ~a~n" label count)
               (printf "~a ~a~n" label (+ count 1))
               (task-yield)
               (loop (+ count 2)))
              (else
                (list label count))))))

  (displayln
    (run-tasks (make-example-task 'a 4)
               (make-example-task 'b 8)
               (make-example-task 'c 6))))