; Copyright 2024-2026 Kirk Rader

(module factorial racket/base

  (provide !)

  ; naive implementation of n!, susceptible to stack-overflow
  ;
  ; this is a literal implementation of the following traditional mathematical formula in scheme:

  ;       /‾ 1,         if n <= 1
  ; n! = {
  ;       \_ n(n-1)!,   otherwise

  ; e.g. 4! = 4*3! = 4*3*2! = 4*3*2*1! = 4*3*2*1 = 24
  ;
  ; this implementation is mathematically correct, but the range of n is limited by the amount of
  ; memory available in the call stack at runtime
  (define (factorial1 n)
    (if (<= n 1)
        1
        (* n (factorial1 (- n 1)))))

  ; don't do this!
  ;
  ; you can, of course, but expect pitying glances and unkind remarks during code reviews by
  ; experienced scheme programmers even though this is the only practical approach in most programming
  ; languages, even other dialects of lisp
  ;
  ; this replaces the traditional, explicitly self-referential definition of n! with a version where
  ; the self-reference is masked behind a looping special form (which the scheme compiler will
  ; transform under the covers into something much more like that in factorial3, by syntax
  ; transformations and application of compile-time CPS optimizations)
  (define (factorial2 n)
    (let ((a 1))
      (do ((x n (- x 1)))
        ((<= x 1) a)
        (set! a (* a x)))))

  ; tail-recursive, if a bit verbose, implementation of n! that is not susceptible to stack-overflow
  ;
  ; this is a mathematically equivalent variation of the traditional formula but using a (still
  ; self-referential) helper function:
  ;
  ; n! = f(n, 1)
  ;                  /‾ a,            if x <= 1
  ; where f(x, a) = {
  ;                  \_ f(x-1, ax),   otherwise
  ;
  ; while f explicitly implements the same self-recursive logic as factorial1, it does so by making
  ; the recursive call in tail-position, which in scheme makes all the difference. the scheme
  ; specification requires that the compiler detect such tail-calls and optimize them such that they
  ; perform as or more efficiently than special-purpose looping constructs like "do" while not growing
  ; the stack
  ;
  ; e.g. 4! = f(4,1) = f(3, 4*1) = f(2, 4*3*1) = f(1, 4*3*2*1) = 24
  (define (factorial3 n)
    (letrec ((f (lambda (x a)
                  (if (<= x 1)
                      a
                      (f (- x 1) (* a x))))))
      (f n 1)))

  ; idiomatic implementation of the same logic as in factorial3
  ;
  ; this version implements the helper function, f, using a named let, thus acheiving a simpler syntax
  ; that looks closer to the original, non-tail-recursive version in factorial1 while still
  ; benefitting from tail-call optimization
  (define (! n)
    (let f ((x n)
            (a 1))
      (if (<= x 1)
          a
          (f (- x 1) (* a x)))))


  (module+ test

    (require rackunit)

    (let ((result (factorial1 5)))
      (check = result 120 (format "expected 120, got ~A" result)))

    (let ((result (factorial2 5)))
      (check = result 120 (format "expected 120, got ~A" result)))

    (let ((result (factorial3 5)))
      (check = result 120 (format "expected 120, got ~A" result)))

    (let ((result (! 5)))
      (check = result 120 (format "expected 120, got ~A" result))))

  (module+ main

    (printf "100! = ~a~n" (! 100))))