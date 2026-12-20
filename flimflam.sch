;; -*- fill-column: 80 -*-

(include-source-code)
(load "setup.sch")
(setup 'target: 'flimflam 'native)
(build-config-files)
(load-compiler)

;; Taken from driver-larceny.sch because driver-twobit.sch does not include
;; these definitions, for whatever reason.

(define (source-file-name)
  (let ((fn (current-source-file)))
    (if (string? fn)
        (let ((sym (string->symbol fn)))
          (current-source-file sym)
          sym)
        fn)))

(define (twobit:source-location-recorder position-table)
  (set! source-file-positions position-table)
  (unspecified))

(source-location-recorder twobit:source-location-recorder)

;; End source tracking

(define (compile-bootstrap-file filename)
  (parameterize ((include-procedure-names #f)
		 (include-variable-names #f)
		 (include-source-code #f))
    (compile-file filename)))

;; Let $LARCENY be this Larceny source tree.
;;
;; The list of files for flimflam mirrors common-heap-files in
;; $LARCENY/src/Lib/makefile.sch as much as possible.
;; 
;; Files in ../flimflam/larceny/src/lib are broadly copies of files from in
;; $LARCENY/src/lib.
;;
;; Files in ../flimflam/lib are broadly replacements for bits commented out from
;; the copied Larceny files.

(define (compile-heap-files)
  (for-each assemble-file
	    '("../flimflam/larceny/src/lib/common/malcode.mal"))
  (for-each (lambda (f)
	      (display f)
	      (newline)
	      (compile-file f))
	    '("../flimflam/lib/syscall.sch"
	      "../flimflam/lib/debugmsg.sch"
	      "../flimflam/larceny/src/lib/common/layouts.sch"
	      "../flimflam/larceny/src/lib/common/typetags.sch"
	      "../flimflam/larceny/src/lib/common/syscall-id.sch"
	      "../flimflam/larceny/src/lib/common/sys-unix.sch"
	      "../flimflam/larceny/src/lib/common/system-interface.sch"
	      "../flimflam/larceny/src/lib/common/error0.sch"
	      "../flimflam/larceny/src/lib/arch/fence/primops.sch"
	      "../flimflam/larceny/src/lib/common/sysparam.sch"
	      "../flimflam/larceny/src/lib/common/struct.sch"
	      "../flimflam/larceny/src/lib/common/command-line.sch"
	      "../flimflam/larceny/src/lib/common/list.sch"
	      "../flimflam/larceny/src/lib/common/vector.sch"
	      "../flimflam/larceny/src/lib/common/bytevector.sch"
	      "../flimflam/larceny/src/lib/common/string.sch"
	      "../flimflam/larceny/src/lib/common/control.sch"
	      ;"../flimflam/lib/interrupts.sch"
	      "../flimflam/larceny/src/lib/common/hash.sch"
	      "../flimflam/larceny/src/lib/common/preds.sch"
	      "../flimflam/larceny/src/lib/common/oblist.sch"
	      ;"../flimflam/lib/oblist-init.sch"
	      "../flimflam/larceny/src/lib/common/mcode.sch"
	      ;; Skipping memstats.sch for the time being
	      "../flimflam/larceny/src/lib/common/record.sch"
	      "../flimflam/larceny/src/lib/common/condition.sch"
	      )))

