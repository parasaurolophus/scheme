#lang racket

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
; Adapted to Racket from Appendix A of Dybvig & Hieb, "Engines from Continuations" [1988]
;
; This is the most general-purpose version of engines presented by Dybvig & Hieb in their original
; paper on the subject of engines. It supports nesting engines (i.e. engines that are created and run
; within the bodies of engine procedures) and dynamically choosing which engine to resume when a given
; engine terminates. The latter supports complex flows-of-control for tasks such as breadth-first
; search.
;
; Note that this version of engines should not be confused with those provided by the racket/engine
; package. For production purposes, racket's thread-based engines are greatly to be preferred. This
; version is presented for historical and tutorial purposes. In particular, this version demonstrates
; that Scheme's first-class continuations together with tail-call optimization is sufficiently
; powerful to implement any kind of flow-of-control, including cooperative multitasking of the sort
; that was standard in microcomputer operating systems of the 1980's and 1990's, and is still in
; extremely wide-spread use in browser-based web applications and platforms like node.js (an
; asynchronous function in javascript that relies on promises is an example of modern-day cooperative
; multitasking; ditto for Go's `go` statement).

(provide concurrent-or
         decrement-timer!
         first-true
         make-engine
         make-simple-engine)

(define clock 0)

(define handler (void))

(define stack '())

(define (start-timer ticks new-handler)
  (set! handler new-handler)
  (set! clock ticks))

(define (stop-timer)
  (define remaining clock)
  (set! clock 0)
  (set! handler (void))
  remaining)

(define (decrement-timer!)
  (when (> clock 0)
    (set! clock (- clock 1))
    (and (= clock 0)
         (procedure? handler)
         (handler))))

(define ((simplify engine) ticks return expire)
  (engine ticks
          (lambda (value ticks _engine-maker) (return value ticks))
          (lambda (engine) (expire (simplify engine)))))

(define ((new-engine proc id) ticks return expire)
  ((call/cc (lambda (k)
              (run proc
                   (stop-timer)
                   ticks
                   (lambda (value ticks engine-maker)
                     (k (lambda () (return value ticks engine-maker))))
                   (lambda (engine) (k (lambda () (expire engine))))
                   id)))))

(define (run resume parent child return expire id)
  (define ticks (if (and (active?) (< parent child)) parent child))
  (push (- parent ticks) (- child ticks) return expire id)
  (resume ticks))

(define (go ticks)
  (when (active?)
    (if (= ticks 0)
        (timer-handler)
        (start-timer ticks timer-handler))))

(define (do-return proc value ticks id1)
  (pop (lambda (parent child return expire id2)
         (cond
           [(eq? id1 id2)
            (go (+ parent ticks))
            (return value (+ child ticks) (lambda (value) (new-engine (proc value) id1)))]
           [else
            (do-return (lambda (value)
                         (lambda (new-ticks)
                           (run (proc value) new-ticks (+ child ticks) return expire id2)))
                       value
                       (+ parent ticks)
                       id1)]))))

(define (do-expire resume)
  (pop (lambda (parent child return expire id)
         (cond
           [(> child 0) (do-expire (lambda (ticks) (run resume ticks child return expire id)))]
           [else
            (go parent)
            (expire (new-engine resume id))]))))

(define (timer-handler)
  (go (call/cc do-expire)))

(define (push . l)
  (set! stack (cons l stack)))

(define (pop handler)
  (when (null? stack)
    (error 'engine "attempt to return from inactive engine"))
  (define top (car stack))
  (set! stack (cdr stack))
  (apply handler top))

(define (active?)
  (pair? stack))

(define (make-engine proc)
  (letrec ((engine-return
             (lambda (value)
               (call/cc
                 (lambda (k)
                   (do-return
                     (lambda (value)
                       (lambda (ticks)
                         (go ticks)
                         (k value)))
                     value
                     (stop-timer)
                     engine-return))))))
    (new-engine (lambda (ticks)
                  (go ticks)
                  (proc engine-return)
                  (error 'engine "invalid completion"))
                engine-return)))

(define (make-simple-engine proc)
  (simplify
    (make-engine
      (lambda (engine-return)
        (engine-return (proc))))))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
; Wrap each thunk in an engine and run them all in a round-robin queue. Terminate the queue when one
; of the engines returns a value other than #f or all engines complete. Note that this will work
; correctly even if one or more engines would never complete, so long as at least one engine
; completes with a result other than #f.
(define (first-true . thunks)
  (letrec ((engines '())
           (enqueue (lambda (engine)
                      (set! engines (append engines (list engine)))))
           (dequeue (lambda ()
                      (unless (pair? engines)
                        (error 'dequeue "queue is empty"))
                      (define engine (car engines))
                      (set! engines (cdr engines))
                      engine))
           (run (lambda ()
                  (and (pair? engines)
                       ((dequeue)
                        1
                        (lambda (result _ticks) (or result (run)))
                        (lambda (engine) (enqueue engine) (run)))))))
    (for-each (lambda (thunk)
                (enqueue (make-simple-engine thunk)))
              thunks)
    (run)))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
; Co-operative multi-tasking version of "or" that uses first-true (q.v.)
(define-syntax concurrent-or
  (syntax-rules ()
    ((_)
     #f)
    ((_ expression ...)
     (first-true (lambda () (decrement-timer!) expression) ...))))

; Unit tests
;
;    raco test dh-engines.rkt
(module+ test

  (require rackunit)

  ; test start-timer and decrement-timer
  (let ((count 0))
    (call/cc
      (lambda (escape)
        (letrec ((handler (lambda () (escape count)))
                 (loop (lambda ()
                         (set! count (+ count 1))
                         (decrement-timer!)
                         (loop))))
          (dynamic-wind
            (lambda () (start-timer 2 handler))
            loop
            stop-timer))))
    (check-= count 2 0))

  (define counts (make-hash))

  (define (finite-loop label n result)
    (let loop ((count 0))
      (decrement-timer!)
      (cond ((>= count n) result)
            (else
              (hash-update! counts label add1 0)
              (loop (+ count 1))))))

  (define (infinite-loop label)
    (let loop ((count 0))
      (decrement-timer!)
      (hash-update! counts label add1 0)
      (loop (+ count 1))))

  (check-eq?

    (concurrent-or (finite-loop 'a 4 #f)
                   (infinite-loop '∞)
                   (finite-loop 'b 6 'b))
    'b)

  (check-= (hash-ref counts 'a) 4 0)
  (check-= (hash-ref counts '∞) 7 0)
  (check-= (hash-ref counts 'b) 6 0))

; Program entry point
;
;    racket dh-engines.rkt
(module+ main

  (define (finite-loop label n result)
    (let loop ((count 0))
      (decrement-timer!)
      (cond ((>= count n) result)
            (else
              (printf "~a ~a~n" label count)
              (loop (+ count 1))))))

  (define (infinite-loop label)
    (let loop ((count 0))
      (decrement-timer!)
      (printf "~a ~a~n" label count)
      (loop (+ count 1))))

  (concurrent-or (finite-loop 'a 4 #f)
                 (infinite-loop '∞)
                 (finite-loop 'b 6 'b)))