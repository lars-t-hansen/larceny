;; Copyright 1991 Lightship Software, Incorporated.
;;
;; 9 January 2022 / lars.t.hansen@gmail.com
;;
;; Asm/Flimflam/pass5p2.sch -- Flimflam machine assembler.
;;
;; The Flimflam assembler just encodes MacScheme machine language into
;; a bytecode stream.  The concrete instruction layouts are defined in
;; flimflam/instructions.h.

;; Overrides the procedure of the same name in Asm/Shared/pass5p1.sch.

(define (assembly-table) $flimflam-assembly-table$)

;; Controls listing of instructions during assembly.

(define listify? #f)

;; Table of assembler procedures.

(define $flimflam-assembly-table$
  (make-vector
   *number-of-mnemonics*
   (lambda (instruction as)
     (asm-error "Unrecognized mnemonic " instruction))))

(define (define-instruction i proc)
  (vector-set! $flimflam-assembly-table$ i proc)
  #t)

(define (list-instruction name instruction)
  (if listify?
      (begin (display list-indentation)
             (display "        ")
             (display name)
             (display (make-string (max (- 12 (string-length name)) 1)
                                   #\space))
             (if (not (null? (cdr instruction)))
                 (begin (write (cadr instruction))
                        (do ((operands (cddr instruction)
                                       (cdr operands)))
                            ((null? operands))
                            (write-char #\,)
                            (write-char #\space)
                            (if (symbol? (car operands)) ; Else .n|3 etc are unreadable
                                (display (car operands))
                                (write (car operands))))))
             (newline)
             (flush-output-port))))

(define (list-label instruction)
  (if listify?
      (begin (display list-indentation)
             (write-char #\L)
             (write (cadr instruction))
             (newline))))

(define (list-lambda-start instruction)
  (list-instruction "lambda" (list $lambda '* (operand2 instruction)))
  (set! list-indentation (string-append list-indentation "|   ")))

(define (list-lambda-end)
  (set! list-indentation
        (substring list-indentation
                   0
                   (- (string-length list-indentation) 4))))

(define list-indentation "")

;; Peephole optimization currently a no-op.

(define (peep as)
  #t)

;; Pseudo-instructions.

(define-instruction $.label
  (lambda (instruction as)
    (list-label instruction)
    (emit-label! as (make-asm-label as (operand1 instruction)))))

(define-instruction $.proc
  (lambda (instruction as)
    (list-instruction ".proc" instruction)))

(define-instruction $.proc-doc
  (lambda (instruction as)
    (list-instruction ".proc-doc" instruction)
    (add-documentation as (operand1 instruction))))

(define-instruction $.cont
  (lambda (instruction as)
    (list-instruction ".cont" instruction)))

(define-instruction $.align
  (let ((nop-bits (bytevector 28)))
    (lambda (instruction as)
      (list-instruction ".align" instruction)
      (let loop ()
	(if (not (zero? (remainder (here as) $bytewidth.code-align)))
            (begin
	      (emit! as nop-bits)
              (loop)))))))

(define-instruction $.end
  (lambda (instruction as)
    #t))

(define-instruction $.singlestep
  (lambda (instruction as)
    ;; Single-stepping can be provided by the interpreter.
    #t))

;; Instructions.

(define-instruction $nop
  (let ((bits (bytevector 28)))
    (lambda (instruction as)
      (list-instruction "nop" instruction)
      (emit! as bits))))

(define-instruction $op1
  (let ((bits (bytevector 0 0)))
    (lambda (instruction as)
      (list-instruction "op1" instruction)
      (emit-fixup! as 1 1 (op1-primcode (operand1 instruction)))
      (emit! as bits))))

(define-instruction $op2
  (let ((bits (bytevector 1 0 0)))
    (lambda (instruction as)
      (list-instruction "op2" instruction)
      (emit-fixup! as 1 1 (op2-primcode (operand1 instruction)))
      (emit-fixup! as 2 1 (operand2 instruction))
      (emit! as bits))))

(define-instruction $op3
  (let ((bits (bytevector 2 0 0 0)))
    (lambda (instruction as)
      (list-instruction "op3" instruction)
      (emit-fixup! as 1 1 (op3-primcode (operand1 instruction)))
      (emit-fixup! as 2 1 (operand2 instruction))
      (emit-fixup! as 3 1 (operand3 instruction))
      (emit! as bits))))

(define-instruction $op2imm
  (let ((bits (bytevector 3 0 0 0)))
    (lambda (instruction as)
      (list-instruction "op2imm" instruction)
      (emit-fixup! as 1 1 (op2-primcode (operand1 instruction)))
      (let ((imm (cond ((char? (operand2 instruction))
			(char->integer (operand2 instruction)))
		       ((fixnum? (operand2 instruction))
			(operand2 instruction))
		       ((eq? (operand2 instruction) #t)
			$imm.true)
		       ((eq? (operand2 instruction) #f)
			$imm.false)
		       ((eq? (operand2 instruction) '())
			$imm.null)
		       (else
			(error "Immediate of unknown type" (operand2 instruction))))))
	(emit-fixup! as 2 2 imm)
	(emit! as bits)))))

(define-instruction $const
  (let ((bits (bytevector 6 0 0 0)))
    (lambda (instruction as)
      (list-instruction "const" instruction)
      (emit-fixup! as 1 3 (emit-datum as (operand1 instruction)))
      (emit! as bits))))

(define-instruction $global
  (let ((bits (bytevector 7 0 0 0)))
    (lambda (instruction as)
      (list-instruction "global" instruction)
      (emit-fixup! as 1 3 (emit-global as (operand1 instruction)))
      (emit! as bits))))

(define-instruction $setglbl
  (let ((bits (bytevector 8 0 0 0)))
    (lambda (instruction as)
      (list-instruction "setglbl" instruction)
      (emit-fixup! as 1 3 (emit-global as (operand1 instruction)))
      (emit! as bits))))

(define-instruction $lambda
  (let ((bits (bytevector 4 0 0 0 0 0 0 0 0)))
    (lambda (instruction as)
      (let ((code-offset  #f)
            (const-offset #f))
	(list-lambda-start instruction)
	(assemble-nested-lambda as
				(operand1 instruction)
				(operand3 instruction) ; documentation
				(lambda (nested-as segment)
                                  (set-constant! as code-offset (car segment))
                                  (set-constant! as const-offset (cdr segment))))
	(list-lambda-end)
	(let ((n (operand2 instruction)))
          (set! code-offset  (emit-codevector as 0))
          (set! const-offset (emit-constantvector as 0))
	  (emit-fixup! as 1 2 (operand2 instruction))
	  (emit-fixup! as 3 3 code-offset)
	  (emit-fixup! as 6 3 const-offset)
	  (emit! as bits))))))

(define-instruction $lexes
  (let ((bits (bytevector 5 0 0)))
    (lambda (instruction as)
      (list-instruction "lexes" instruction)
      (emit-fixup! as 1 2 (operand1 instruction))
      (emit! as bits))))

(define-instruction $args=
  (let ((bits (bytevector 18 0 0)))
    (lambda (instruction as)
      (list-instruction "args=" instruction)
      (emit-fixup! as 1 2 (operand1 instruction))
      (emit! as bits))))

(define-instruction $args>=
  (let ((bits (bytevector 19 0 0)))
    (lambda (instruction as)
      (list-instruction "args>=" instruction)
      (emit-fixup! as 1 2 (operand1 instruction))
      (emit! as bits))))

(define-instruction $invoke
  (let ((bits (bytevector 20 0 0)))
    (lambda (instruction as)
      (list-instruction "invoke" instruction)
      (emit-fixup! as 1 2 (operand1 instruction))
      (emit! as bits))))

(define-instruction $return
  (let ((bits (bytevector 25 0 0)))
    (lambda (instruction as)
      (list-instruction "return" instruction)
      (emit! as bits))))

(define-instruction $setrtn
  (let ((bits (bytevector 22 0 0 0)))
    (lambda (instruction as)
      (list-instruction "setrtn" instruction)
      (emit-fixup-label! as 1 3 (make-asm-label as (operand1 instruction)))
      (emit! as bits))))

(define-instruction $apply
  (let ((bits (bytevector 27 0 0)))
    (lambda (instruction as)
      (list-instruction "apply" instruction)
      (emit-fixup! as 1 1 (operand1 instruction))
      (emit-fixup! as 2 1 (operand2 instruction))
      (emit! as bits))))

(define-instruction $save
  (let ((bits (bytevector 21 0 0)))
    (lambda (instruction as)
      (let ((n (operand1 instruction)))
	(if (not (negative? n))
            (begin
              (list-instruction "save" instruction)
	      (emit-fixup! as 1 2 n)
	      (emit! as bits)))))))

(define-instruction $restore
  (let ((bits (bytevector 23 0)))
    (lambda (instruction as)
      (let ((n (operand1 instruction)))
	(if (not (negative? n))
            (begin
              (list-instruction "restore" instruction)
	      (emit-fixup! as 1 1 n)
	      (emit! as bits)))))))

(define-instruction $pop
  (let ((bits (bytevector 24 0 0)))
    (lambda (instruction as)
      (let ((n (operand1 instruction)))
	(if (not (negative? n))
	    (begin
              (list-instruction "pop" instruction)
	      (emit-fixup! as 1 2 n)
	      (emit! as bits)))))))

(define-instruction $stack
  (let ((bits (bytevector 11 0 0)))
    (lambda (instruction as)
      (list-instruction "stack" instruction)
      (emit-fixup! as 1 2 (operand1 instruction))
      (emit! as bits))))

(define-instruction $setstk
  (let ((bits (bytevector 12 0 0)))
    (lambda (instruction as)
      (list-instruction "setstk" instruction)
      (emit-fixup! as 1 2 (operand1 instruction))
      (emit! as bits))))

(define-instruction $load
  (let ((bits (bytevector 13 0 0 0)))
    (lambda (instruction as)
      (list-instruction "load" instruction)
      (emit-fixup! as 1 1 (operand1 instruction))
      (emit-fixup! as 2 2 (operand2 instruction))
      (emit! as bits))))

(define-instruction $store
  (let ((bits (bytevector 14 0 0 0)))
    (lambda (instruction as)
      (list-instruction "store" instruction)
      (emit-fixup! as 1 1 (operand1 instruction))
      (emit-fixup! as 2 2 (operand2 instruction))
      (emit! as bits))))

(define-instruction $lexical
  (let ((bits (bytevector 9 0 0 0)))
    (lambda (instruction as)
      (list-instruction "lexical" instruction)
      (emit-fixup! as 1 1 (operand1 instruction))
      (emit-fixup! as 2 2 (operand2 instruction))
      (emit! as bits))))

(define-instruction $setlex
  (let ((bits (bytevector 10 0 0 0)))
    (lambda (instruction as)
      (list-instruction "setlex" instruction)
      (emit-fixup! as 1 1 (operand1 instruction))
      (emit-fixup! as 2 2 (operand2 instruction))
      (emit! as bits))))

(define-instruction $reg
  (let ((bits (bytevector 15 0)))
    (lambda (instruction as)
      (list-instruction "reg" instruction)
      (emit-fixup! as 1 1 (operand1 instruction))
      (emit! as bits))))

(define-instruction $setreg
  (let ((bits (bytevector 16 0)))
    (lambda (instruction as)
      (list-instruction "setreg" instruction)
      (emit-fixup! as 1 1 (operand1 instruction))
      (emit! as bits))))

(define-instruction $movereg
  (let ((bits (bytevector 17 0 0)))
    (lambda (instruction as)
      (list-instruction "movereg" instruction)
      (emit-fixup! as 1 1 (operand1 instruction))
      (emit-fixup! as 2 2 (operand2 instruction))
      (emit! as bits))))

(define-instruction $jump
  (let ((bits (bytevector 29 0 0 0 0)))
    (lambda (instruction as)
      (list-instruction "jump" instruction)
      (emit-fixup! as 1 1 (operand1 instruction))
      (emit-fixup-label! as 2 3 (make-asm-label as (operand2 instruction)))
      (emit! as bits))))

(define-instruction $skip
  (let ((bits (bytevector 32 0 0 0)))
    (lambda (instruction as)
      (list-instruction "skip" instruction)
      (emit-fixup-label! as 1 3 (make-asm-label as (operand1 instruction)))
      (emit! as bits))))

(define-instruction $branch
  (let ((bits (bytevector 30 0 0 0)))
    (lambda (instruction as)
      (list-instruction "branch" instruction)
      (emit-fixup-label! as 1 3 (make-asm-label as (operand1 instruction)))
      (emit! as bits))))

(define-instruction $branchf
  (let ((bits (bytevector 31 0 0 0)))
    (lambda (instruction as)
      (list-instruction "branchf" instruction)
      (emit-fixup-label! as 1 3 (make-asm-label as (operand1 instruction)))
      (emit! as bits))))

(define-instruction $check
  (let ((bits (bytevector 33 0 0 0)))
    (lambda (instruction as)
      (list-instruction "branchf" instruction)
      (emit-fixup-label! as 1 3 (make-asm-label as (operand4 instruction)))
      (emit! as bits))))

(define-instruction $trap
  (let ((bits (bytevector 34 0 0 0 0 0)))
    (lambda (instruction as)
      (list-instruction "trap" instruction)
      (emit-fixup! as 1 1 (operand1 instruction))
      (emit-fixup! as 2 1 (operand2 instruction))
      (emit-fixup! as 3 1 (operand3 instruction))
      (emit-fixup! as 4 2 (operand4 instruction))
      (emit! as bits))))

(define-instruction $const/setreg
  (let ((bits (bytevector 35 0 0 0 0)))
    (lambda (instruction as)
      (list-instruction "const/setreg" instruction)
      (emit-fixup! as 1 1 (operand2 instruction))
      (emit-fixup! as 2 3 (emit-datum as (operand1 instruction)))
      (emit! as bits))))


