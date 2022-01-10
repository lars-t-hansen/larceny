(load "setup.sch")
(setup 'target: 'flimflam 'native)
(build-config-files)
(load-compiler)

(define (test1)
  (compile&assemble '(letrec ((fib (lambda (n) (if (< n 2) n (+ (fib (- n 1)) (fib (- n 2))))))) (fib 10))))
