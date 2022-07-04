(include-source-code)
(load "setup.sch")
(setup 'target: 'flimflam 'native)
(build-config-files)
(load-compiler)

(define (compile-bootstrap-file filename)
  (parameterize ((include-procedure-names #f)
		 (include-variable-names #f))
    (compile-file filename)))

(define (compile-heap-files)
  (for-each compile-file
	    '("../flimflam/larceny/raw-apply.sch"
	      "../flimflam/larceny/symbols.sch"
	      "../flimflam/larceny/control.sch"
	      "../flimflam/larceny/primops.sch"
	      "../flimflam/larceny/error.sch")))

