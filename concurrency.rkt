; Copyright 2026 Kirk Rader

(module concurrency racket/base

  (provide run-tasks
           schedule-task
           task-yield)

  ; The continuation to invoke when task-yield is called.
  ;
  ; See run-tasks, task-yield
  (define next-task (void))

  ; FIFO queue of tasks to run.
  ;
  ; See run-tasks, schedule-task
  (define task-queue '())

  ; Cooperative multi-tasking executor.
  ;
  ; Append the given tasks to queue then run all the queued tasks in a round-robin fashionq.
  ;
  ; Before calling each task, set continue such that it will return to the start of the next
  ; iteration; i.e. invoking continue will dequeue the next task, if any, and run it.
  ;
  ; Return the result of the last expression in the last task that was executed or #<void> if no tasks
  ; completed.
  ;
  ; See schedule-task, task-yield
  (define (run-tasks . tasks)
    (set! task-queue (append task-queue tasks))
    (let loop ((result (void)))
      (call/cc
        (lambda (k)
          (set! next-task k)))
      (if (pair? task-queue)
          (let ((task (car task-queue)))
            (set! task-queue (cdr task-queue))
            (loop (task)))
          result)))

  ; Append the given task to the queue.
  ;
  ; A task is simply a thunk to be executed by run-task with next-task bound appropriately.
  ;
  ; See run-task, task-yield
  (define (schedule-task task)
    (set! task-queue (append task-queue (list task))))

  ; Append a new task to the queue that will resume execution of that called task-yield then invoke
  ; the next-task continuation.
  (define (task-yield)
    (call/cc
      (lambda (resume)
        (schedule-task (lambda () (resume (void))))
        (next-task (void)))))

  (module+ test

    (require rackunit)

    (define counts (make-hash))

    (define (make-test-task label n)
      (lambda ()
        (let loop ((count 0))
          (cond ((< count n)
                 (hash-set! counts label (+ 1 (hash-ref counts label 0)))
                 (task-yield)
                 (loop (+ count 1)))
                (else
                  (list label (hash-ref counts label)))))))

    (check-equal? (run-tasks (make-test-task 'a 3)
                             (make-test-task 'b 5)
                             (make-test-task 'c 4))
                  `(b 5))
    (check-= (hash-ref counts 'a) 3 0)
    (check-= (hash-ref counts 'b) 5 0)
    (check-= (hash-ref counts 'c) 4 0))


  (module+ main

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

    (run-tasks (make-example-task 'a 4)
               (make-example-task 'b 8)
               (make-example-task 'c 6))))