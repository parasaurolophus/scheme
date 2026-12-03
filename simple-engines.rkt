#lang racket/base

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
; Lightly adapted to Racket from Dybvig & Hieb, "Engines from Continuations" [1988]
;
; This is the simplest version of the engines abstraction. It requires the smallest amount of code and
; is easiest to understand of the versions presented in that paper, but has certain limitations (e.g.
; no overlapping engines, strictly sequential engine execution). See ./dh-engines.rkt for the most
; fully-featured variant.
;
; For maximum portability, the only concessions to Racket requirements and conventions in this
; implemetation are the #lang line at the top of the file and the use of (module+ test ...) and
; (module+ main ...)  to make it compatible with the `raco test ...` and `racket ...` command-line
; API's.
;
; To port this to a different dialect of Scheme, simply delete the #lang line, the entire
; (module+ test ...) block, and and extract the invocation of concurrent-or from inside
; (module+ main ...).
;
; Note that this version of engines should not be confused with those provided by the racket/engine
; package. For production purposes, racket's thread-based engines are greatly to be preferred. This
; version is presented for historical and tutorial purposes. In particular, this version demonstrates
; that Scheme's first-class continuations together with tail-call optimization is sufficiently
; powerful to implement any kind of flow-of-control, including cooperative multitasking of the sort
; that was standard in microcomputer operating systems of the 1980's and 1990's, and is still in
; extremely wide-spread use in browser-based web applications and platforms like node.js (an
; asynchronous function in javascript that relies on promises is an example of modern-day cooperative
; multitasking; ditto for Go's `go` statement and the like in other languages).

(provide concurrent-or
         decrement-timer!
         engine-block
         engine-return
         first-true
         make-engine)

(define decrement-timer! #f)
(define make-engine #f)
(define engine-block #f)
(define engine-return #f)

(letrec ((active? #f)
         (do-return #f)
         (do-expire #f)
         (clock 0)
         (handler '())
         (timer-handler
           (lambda ()
             (start-timer!
               (call-with-current-continuation do-expire)
               timer-handler)))
         (start-timer!
           (lambda (ticks new-handler)
             (set! handler new-handler)
             (set! clock ticks)))
         (stop-timer!
           (lambda ()
             (let ((remaining clock))
               (set! clock 0)
               (set! handler '())
               remaining)))
         (new-engine
           (lambda (resume)
             (lambda (ticks return expire)
               (if active?
                   (error 'engine "attempt to nest engines")
                   (set! active? #t))
               ((call-with-current-continuation
                  (lambda (escape)
                    (set! do-return
                          (lambda (value ticks)
                            (set! active? #f)
                            (escape (lambda () (return value ticks)))))
                    (set! do-expire
                          (lambda (resume)
                            (set! active? #f)
                            (escape (lambda () (expire (new-engine resume))))))
                    (resume ticks))))))))

  (set! decrement-timer!
        (lambda ()
          (when (> clock 0)
            (set! clock (- clock 1))
            (when (< clock 1)
              (let ((h handler))
                (stop-timer!)
                (h))))))

  (set! make-engine
        (lambda (thunk)
          (new-engine
            (lambda (ticks)
              (start-timer! ticks timer-handler)
              (engine-return (thunk))))))

  (set! engine-block
        (lambda ()
          (call-with-current-continuation
            (lambda (_)
              (do-expire)))))

  (set! engine-return
        (lambda (value)
          (if active?
              (let ((ticks (stop-timer!)))
                (do-return value ticks))
              (error 'engine "no engine running")))))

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
                (enqueue (make-engine thunk)))
              thunks)
    (run)))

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
;    racket simple-engines.rkt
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