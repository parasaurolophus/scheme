;;; Copyright (c) Kirk Rader 2026

(module dh-engines racket

  ;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
  ; Adapted to racket from Appendix A of Dybvig & Hieb, "Engines from Continuations" [1988]
  ;
  ; This is the most general-purpose version of engines presented by Dybvig & Hieb in their original
  ; paper on the subject of engines. It supports nesting engines (i.e. engines that are created and
  ; run within the bodies of engine procedures) and dynamically choosing which engine to resume when a
  ; given engine terminates. The latter supports complex flows-of-control for tasks such as
  ; breadth-first search.
  ;
  ; No attempt is made here to provide overloaded versions of lambda or other special forms that would
  ; implicitly decrement the timer. This means that you must explicitly call "decrement-timer" in the
  ; bodies of your engine procedures. See ./dh-timer.rkt for convenience macros like timed-lambda,
  ; timed-let, timed-while, etc.
  ;
  ; Note that this version of engines should not be confused with those provided by the racket/engine
  ; package. For production purposes, racket's thread-based engines are greatly to be preferred. This
  ; version is presented for historical and tutorial purposes. In particular, this version
  ; demonstrates that Scheme's first-class continuations together with tail-call optimization is
  ; sufficiently powerful to implement any kind of flow-of-control, including cooperative multitasking
  ; of the sort that was standard in microcomputer operating systems of the 1980's and 1990's, and is
  ; still in extremely wide-spread use in browser-based web applications and platforms like node.js
  ; (an asynchronous function in javascript that relies on promises is an example of modern-day
  ; cooperative multitasking).

  (provide concurrent-or
           decrement-timer
           first-true
           make-engine
           make-simple-engine
           start-timer
           stop-timer
           timed-lambda
           timed-let
           timed-let*
           timed-letrec)

  (define clock 0)

  (define handler (void))

  (define stack '())

  (define (start-timer ticks new-handler)
    (set! handler new-handler)
    (set! clock ticks))

  (define (stop-timer)
    (let ((remaining clock))
      (set! clock 0)
      (set! handler (void))
      remaining))

  (define (decrement-timer)
    (when (> clock 0)
      (set! clock (- clock 1))
      (and (= clock 0)
           (procedure? handler)
           (handler))))

  (define (simplify engine)
    (lambda (ticks return expire)
      (engine
        ticks
        (lambda (value ticks _engine-maker)
          (return value ticks))
        (lambda (engine)
          (expire (simplify engine))))))

  (define (new-engine proc id)
    (lambda (ticks return expire)
      ((call/cc
         (lambda (k)
           (run
             proc
             (stop-timer)
             ticks
             (lambda (value ticks engine-maker)
               (k (lambda ()
                    (return
                      value
                      ticks
                      engine-maker))))
             (lambda (engine)
               (k (lambda ()
                    (expire engine))))
             id))))))

  (define (run resume parent child return expire id)
    (let ((ticks (if (and (active?) (< parent child))
                     parent
                     child)))
      (push (- parent ticks) (- child ticks) return expire id)
      (resume ticks)))

  (define (go ticks)
    (when (active?)
      (if (= ticks 0)
          (timer-handler)
          (start-timer ticks timer-handler))))

  (define (do-return proc value ticks id1)
    (pop (lambda (parent child return expire id2)
           (if (eq? id1 id2)
               (begin
                 (go (+ parent ticks))
                 (return
                   value
                   (+ child ticks)
                   (lambda (value)
                     (new-engine (proc value) id1))))
               (do-return
                 (lambda (value)
                   (lambda (new-ticks)
                     (run
                       (proc value)
                       new-ticks
                       (+ child ticks)
                       return
                       expire
                       id2)))
                 value
                 (+ parent ticks)
                 id1)))))

  (define (do-expire resume)
    (pop (lambda (parent child return expire id)
           (if (> child 0)
               (do-expire (lambda (ticks)
                            (run
                              resume
                              ticks
                              child
                              return
                              expire
                              id)))
               (begin
                 (go parent)
                 (expire (new-engine resume id)))))))

  (define (timer-handler)
    (go (call/cc do-expire)))

  (define (push . l)
    (set! stack (cons l stack)))

  (define (pop handler)
    (if (null? stack)
        (error 'engine "attempt to return from inactive engine")
        (let ((top (car stack)))
          (set! stack (cdr stack))
          (apply handler top))))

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

  (define-syntax timed-lambda
    (syntax-rules ()
      ((_ variables form ...)
       (lambda variables (decrement-timer) form ...))))

  (define-syntax (timed-let stx)
    (syntax-case stx ()
      ((_ bindings)
       #'(let bindings (decrement-timer)))
      ((_ bindings form)
       #'(let bindings (decrement-timer) form))
      ((_ first second form ...)
       (if (identifier? #'first)
           #'(let first second (decrement-timer) form ...)
           #'(let first (decrement-timer) second form ...)))))

  (define-syntax timed-let*
    (syntax-rules ()
      ((_ bindings form ...)
       (let* bindings (decrement-timer) form ...))))

  (define-syntax timed-letrec
    (syntax-rules ()
      ((_ bindings form ...)
       (letrec bindings (decrement-timer) form ...))))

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
                        (if (pair? engines)
                            (let ((engine (car engines)))
                              (set! engines (cdr engines))
                              engine)
                            (error 'dequeue "queue is empty"))))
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
       (first-true (timed-lambda () expression) ...))))

  (module+ test

    (require rackunit)

    ; test start-timer and decrement-timer
    (let ((count 0))
      (call/cc
        (lambda (escape)
          (letrec ((handler (lambda () (escape count)))
                   (loop (lambda ()
                           (set! count (+ count 1))
                           (decrement-timer)
                           (loop))))
            (dynamic-wind
              (lambda () (start-timer 2 handler))
              loop
              stop-timer))))
      (check-= count 2 0))

    ; test timed-lambda
    (let ((count 0))
      (call/cc
        (lambda (escape)
          (letrec ((handler (lambda () (escape count)))
                   (loop (timed-lambda ()
                                       (set! count (+ count 1))
                                       (loop))))
            (dynamic-wind
              (lambda () (start-timer 2 handler))
              loop
              stop-timer))))
      (check-= count 1 0))

    ; test timed-let
    (let ((count 0))
      (call/cc
        (lambda (escape)
          (dynamic-wind
            (lambda () (start-timer 2 (lambda () (escape count))))
            (lambda ()
              (timed-let loop ()
                         (set! count (+ count 1))
                         (loop)))
            stop-timer)))
      (check-= count 1 0))

    ; test timed-let*
    (let ((count 0))
      (call/cc
        (lambda (escape)
          (dynamic-wind
            (lambda () (start-timer 2 (lambda () (escape count))))
            (lambda ()
              (let loop ((_continue #t))
                (timed-let* ((increment (lambda () (set! count (+ count 1))))
                             (f (lambda () (increment))))
                            (f)
                            (loop #t))))
            stop-timer)))
      (check-= count 1 0))

    ; test timed-letrec
    (let ((count 0))
      (call/cc
        (lambda (escape)
          (dynamic-wind
            (lambda () (start-timer 2 (lambda () (escape count))))
            (lambda ()
              (let loop ((_continue #t))
                (timed-letrec ((increment (lambda () (set! count (+ count 1))))
                               (f (lambda () (increment))))
                              (f)
                              (loop #t))))
            stop-timer)))
      (check-= count 1 0))

    (let* ((counts (make-hash))
           ; increment a labeled counter
           (increment (lambda (label)
                        (let ((count (hash-ref counts label 0)))
                          (hash-set! counts label (+ count 1)))))
           ; invoke 3 computations concurrently
           (result (concurrent-or
                     ; a computation that returns #f after 5 iterations
                     (timed-let loop ((count 0))
                                (increment 'a)
                                (if (>= count 4)
                                    #f
                                    (loop (+ count 1))))
                     ; a computation that never terminates
                     (timed-let loop ((count 0))
                                (increment '∞)
                                (loop (+ count 1)))
                     ; a computation that return 'b after 10 iterations
                     (timed-let loop ((count 0))
                                (increment 'b)
                                (if (>= count 9)
                                    'b
                                    (loop (+ count 1)))))))
      ; check result and counts after concurrent-or terminates (which it should, despite the infinite
      ; loop in one of its terms because another does terminate with a value other than #f in a finite
      ; amount of time)
      (check eq? result 'b (format "expected result 'b, got '~a" result))
      (let ((count (hash-ref counts 'a)))
        (check = count 5 (format "expected 'a count to be 5, got ~a" count)))
      (let ((count (hash-ref counts 'b)))
        (check = count 10 (format "expected 'b count to be 10, got ~a" count)))
      (let ((count (hash-ref counts '∞)))
        (check = count 10 (format "expected '∞ count to be 10, got ~a" count)))))

  (module+ main

    (concurrent-or
      (timed-let loop ((count 0))
                 (printf "a ~a~n" count)
                 (if (> count 3)
                     #f
                     (loop (+ count 1))))
      (timed-let loop ((count 0))
                 (printf "∞ ~a~n" count)
                 (loop (+ count 1)))
      (timed-let loop ((count 0))
                 (printf "b ~a~n" count)
                 (if (> count 5)
                     'b
                     (loop (+ count 1)))))))