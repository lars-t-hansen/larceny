;; Copyright 1991 William Clinger    -*- indent-tabs-mode: nil -*-
;;
;; Larceny -- target-specific information for Twobit's Flimflam back-end.
;; 2022-01-09 / lars.t.hansen@gmail.com

;; Issues that need to be resolved at some point
;; - Clean up table to pack it looser, group related operations, rename.  Makes it
;;   easier to add primitives with related primitives rather than "at end", like now.
;; - Aren't creg/creg-set! really obsolete?
;; - Fixnum and flonum primitives are not implemented, not important to do this now.
;; - We must now implement peephole opt for reasonable performance.
;; - Some primitives that do not currently support immediate operands should be
;;   fixed to accept them, cf comments in tables below.

;; The maximum number of fixed arguments that may be followed by a rest
;; argument.  This limitation is removed by the macro expander.

(define @maxargs-with-rest-arg@ 30)

;; FIXME: The following is inherited from Fence, but we should probably have
;; the same behavior as the older back-ends here?
;;
;; On the Flimflam platform, src/Lib/Common/regs.sch, which is loaded before this
;; file, defines the following constants:
;;
;;  *nregs*   is the number of MacScheme machine registers
;;  *lastreg* is the index of the highest register (it's *nregs* - 1)
;;  *nhwregs* is the number of hardware registers
;;
;; At the moment we require *nhwregs* to be equal to *nregs*, if this
;; changes we need a mechanism for exposing that in arch-prefers-reg?,
;; below.

;; Overrides hook defined in common.imp.sch.  See comment immediately
;; above.

(define (arch-prefers-reg? r1 r2)
  #f)

;; Variable names that indicate register targets.

(define *regnames*
  (do ((alist '() (cons (cons (string->symbol
                               (string-append ".REG" (number->string r)))
                              r)
                        alist))
       (r (- *nhwregs* 1) (- r 1)))
      ((<= r 0)
       alist)))

;; A non-inclusive upper bound for the instruction encodings.

(define *number-of-mnemonics* 72)

;; Integrable procedures and procedure-specific source code transformations.
;; Every integrable procedure that takes a varying number of arguments must
;; supply a transformation procedure to map calls into the fixed arity
;; required by the MacScheme machine instructions.

;; The table of integrable procedures.
;; Each entry is a list of the following items:
;;
;;    Procedure name (or #f if the entry is for the use of the assembler only)
;;    Arity (or -1 for special primops like .check!)
;;    Procedure name to be used by the disassembler
;;    Predicate for immediate operands (or #f)
;;    Primop code recognized by the virtual machine, these are relative to the
;;     arity (so '12' for op1 means something other than '12' for op2, but
;;     the latter has the same meaning as '12' for op2imm).
;;    The effects that kill this primop's result
;;    The effects of this primop that kill available expressions

(define (prim-entry name)
  (assq name (twobit-integrable-procedures)))

(define (prim-entry-by-opcodename name)
  (let loop ((x (twobit-integrable-procedures)))
    (cond ((null? x) #f)
          ((eq? (prim-opcodename (car x)) name)
           (car x))
          (else 
           (loop (cdr x))))))

(define prim-arity cadr)
(define prim-opcodename caddr)
(define prim-immediate? cadddr)
(define (prim-primcode entry) (car (cddddr entry)))
;; effects-that-kill-result (cadr (cddddr entry))
;; effects that kill-available (caddr (cddddr entry))

(define (op1-primcode name)
  (prim-primcode (prim-entry-by-opcodename name)))

(define op2-primcode op1-primcode)
(define op3-primcode op1-primcode)

;; This predicate returns #t iff its argument will be represented
;; as a fixnum on the target machine.

;; FIXME: The following is appropriate for 32-bit, but not for 64-bit.

(define smallint?
  (let* ((least (- (expt 2 29)))
         (greatest (- (- least) 1)))
    (lambda (x)
      (and (number? x)
           (exact? x)
           (integer? x)
           (<= least x greatest)))))

;; FIXME: Fence-specific names, rename at least.

(define (fence-imm? x)
  (smallint? x))

;; FIXME: Characters, undefined, unspecified, eof-object, etc?

(define (fence-eq-imm? x)
  (or (fence-imm? x)
      (eq? x #t)
      (eq? x #f)
      (eq? x '())))

(define (valid-typetag? x)
  (and (fixnum? x)
       (<= 0 x 7)))

;; The table of primitives has been extended with kill information
;; used for commoning.

(define (prim-lives-until entry)
  (list-ref entry 5))

(define (prim-kills entry)
  (list-ref entry 6))

(define (twobit-integrable-procedures)
  (case (integrate-procedures)
    ((none)    $minimal-integrable-procedures$)
    ((r4rs)    $r4rs-integrable-procedures$)
    ((r5rs)    $r5rs-integrable-procedures$)
    ((larceny) $usual-integrable-procedures$)
    (else ???)))

;; This table consists of primitives that are introduced by Twobit's
;; source code transformations.

(define $minimal-integrable-procedures$
  (let ((:globals  available:killer:globals)
        (:car      available:killer:car)
        (:cdr      available:killer:cdr)
        (:string   available:killer:string)
        (:vector   available:killer:vector)
        (:cell     available:killer:cell)
        (:io       available:killer:io)
        (:none     available:killer:none)     ; none of the above
        (:all      available:killer:all)      ; all of the above
        (:immortal available:killer:immortal) ; never killed
        (:dead     available:killer:dead)     ; never available
        )

;;   external     arity  internal    immediate   primcode  killed     kills
;;   name                name        predicate             by what
;;                                                         kind of
;;                                                         effect
  `((,name:CAR        1 car              #f             0 ,:car      ,:none)
    (,name:CDR        1 cdr              #f             1 ,:cdr      ,:none)
    (,name:MAKE-CELL  1 make-cell        #f             3 ,:dead     ,:none)
    (,name:CELL-REF   1 cell-ref         #f             4 ,:cell     ,:none)
    (,name:CELL-SET!  2 cell-set!        #f             5 ,:dead     ,:cell)
    (.cell-set!:nwb   2 cell-set!:nwb    #f             6 ,:dead     ,:cell)
    (,name:CONS       2 cons             #f             0 ,:dead     ,:none)

    (.unspecified     0 unspecified      #f             5 ,:dead     ,:none)
    (.undefined       0 undefined        #f             6 ,:dead     ,:none)
    (.fixnum?         1 fixnum?          #f             7 ,:immortal ,:none)
    (.symbol?         1 symbol?          #f             8 ,:immortal ,:none)
    (.char?           1 char?            #f             9 ,:immortal ,:none)
    (.char->integer   1 char->integer    #f            10 ,:immortal ,:none)
    (.char->integer:chr 1 char->integer:chr #f         11 ,:immortal ,:none)
    (.integer->char     1 integer->char     #f         12 ,:immortal ,:none)
    (.integer->char:fix 1 integer->char:fix #f         13 ,:immortal ,:none)
    (.integer->char:trusted 1 integer->char:trusted #f 14 ,:immortal ,:none)
    (.--              1 --               #f            15 ,:immortal ,:none)

    ;; Added for CSE, representation analysis.

    (,name:CHECK!    -1 check!           #f            -1 ,:dead     ,:none)
    (.vector-length:vec 1 vector-length:vec #f         16 ,:immortal ,:none)
    (.vector-ref:trusted
                      2 vector-ref:trusted ,fence-imm?  7 ,:vector   ,:none)
    (.vector-set!:trusted
                      3 vector-set!:trusted #f          1 ,:dead   ,:vector)
    (.vector-set!:trusted:nwb
                      3 vector-set!:trusted:nwb #f      2 ,:dead   ,:vector)
    (.string-length:str
                      1 ustring-length:str #f          17 ,:immortal ,:none)
    (.string-ref:trusted
                      2 ustring-ref:trusted #f          8 ,:string   ,:none)
    (.string-set!:trusted
                      3 ustring-set!:trusted ,fence-imm? 3 ,:dead  ,:string)

    ;; TODO: should support immediate index for bytevector-ref

    (.bytevector-like-length:bvl
                      1 bytevector-like-length:bvl #f  18 ,:immortal ,:none)
    (.bytevector-like-ref:trusted
                      2 bytevector-like-ref:trusted #f  9 ,:string   ,:none)
    (.bytevector-like-set!:trusted
                      3 bytevector-like-set!:trusted #f 4 ,:dead     ,:string)

    (.car:pair        1 car:pair         #f            19 ,:car      ,:none)
    (.cdr:pair        1 cdr:pair         #f            20 ,:cdr      ,:none)

    (.+:idx:idx       2 +:idx:idx        ,fence-imm?   10 ,:immortal ,:none)
    (.+:fix:fix       2 +:fix:fix        ,fence-imm?   11 ,:immortal ,:none)
    (.-:idx:idx       2 -:idx:idx        ,fence-imm?   12 ,:immortal ,:none)
    (.-:fix:fix       2 -:fix:fix        ,fence-imm?   13 ,:immortal ,:none)

    (.=:fix:fix       2 =:fix:fix        ,fence-imm?   35 ,:immortal ,:none)
    (.<:fix:fix       2 <:fix:fix        ,fence-imm?   36 ,:immortal ,:none)
    (.<=:fix:fix      2 <=:fix:fix       ,fence-imm?   37 ,:immortal ,:none)
    (.>=:fix:fix      2 >=:fix:fix       ,fence-imm?   38 ,:immortal ,:none)
    (.>:fix:fix       2 >:fix:fix        ,fence-imm?   39 ,:immortal ,:none)
    
    (.fxlognot        1 fxlognot         #f            21 ,:immortal ,:none)
    (.fxlogand        2 fxlogand         #f            40 ,:immortal ,:none)
    (.fxlogior        2 fxlogior         #f            41 ,:immortal ,:none)
    (.fxlogxor        2 fxlogxor         #f            42 ,:immortal ,:none)
    (.fxlsh           2 fxlsh            #f            43 ,:immortal ,:none)
    (.fxrsha          2 fxrsha           #f            44 ,:immortal ,:none)
    (.fxrshl          2 fxrshl           #f            45 ,:immortal ,:none)

    (.+:flo:flo       2 +:flo:flo        #f            46 ,:immortal ,:none)
    (.-:flo:flo       2 -:flo:flo        #f            47 ,:immortal ,:none)
    (.*:flo:flo       2 *:flo:flo        #f            48 ,:immortal ,:none)
    (./:flo:flo       2 /:flo:flo        #f            49 ,:immortal ,:none)

    (.=:flo:flo       2 =:flo:flo        #f            50 ,:immortal ,:none)
    (.<:flo:flo       2 <:flo:flo        #f            51 ,:immortal ,:none)
    (.<=:flo:flo      2 <=:flo:flo       #f            52 ,:immortal ,:none)
    (.>:flo:flo       2 >:flo:flo        #f            53 ,:immortal ,:none)
    (.>=:flo:flo      2 >=:flo:flo       #f            54 ,:immortal ,:none)

    (.flimflam-syscall 2 flimflam-syscall #f            1 ,:dead      ,:all)
    )))

(define $r4rs-integrable-procedures$
  (let ((:globals  available:killer:globals)
        (:car      available:killer:car)
        (:cdr      available:killer:cdr)
        (:string   available:killer:string)
        (:vector   available:killer:vector)
        (:cell     available:killer:cell)
        (:io       available:killer:io)
        (:none     available:killer:none)     ; none of the above
        (:all      available:killer:all)      ; all of the above
        (:immortal available:killer:immortal) ; never killed
        (:dead     available:killer:dead)     ; never available
        )

;;   external     arity  internal    immediate   primcode  killed     kills
;;   name                name        predicate             by what
;;                                                         kind of
;;                                                         effect
 (append
  `((eof-object       0 eof-object       #f            22 ,:dead     ,:none)
    (not              1 not              #f            23 ,:immortal ,:none)
    (null?            1 null?            #f            24 ,:immortal ,:none)
    (pair?            1 pair?            #f            25 ,:immortal ,:none)
    (eof-object?      1 eof-object?      #f            26 ,:immortal ,:none)
    (car              1 car              #f             0 ,:car      ,:none)
    (cdr              1 cdr              #f             1 ,:cdr      ,:none)
    (symbol?          1 symbol?          #f             8 ,:immortal ,:none)
    (number?          1 complex?         #f            28 ,:immortal ,:none)
    (complex?         1 complex?         #f            28 ,:immortal ,:none)
    (real?            1 rational?        #f            29 ,:immortal ,:none)
    (rational?        1 rational?        #f            29 ,:immortal ,:none)
    (integer?         1 integer?         #f            30 ,:immortal ,:none)
    (exact?           1 exact?           #f            31 ,:immortal ,:none)
    (inexact?         1 inexact?         #f            32 ,:immortal ,:none)
    (exact->inexact   1 exact->inexact   #f            33 ,:immortal ,:none)
    (inexact          1 exact->inexact   #f            33 ,:immortal ,:none)
    (exact            1 inexact->exact   #f            34 ,:immortal ,:none)
    (inexact->exact   1 inexact->exact   #f            34 ,:immortal ,:none)
    (round            1 round            #f            35 ,:immortal ,:none)
    (truncate         1 truncate         #f            36 ,:immortal ,:none)
    (zero?            1 zero?            #f            37 ,:immortal ,:none)
    (real-part        1 real-part        #f            38 ,:immortal ,:none)
    (imag-part        1 imag-part        #f            39 ,:immortal ,:none)
    (char?            1 char?            #f             9 ,:immortal ,:none)
    (char->integer    1 char->integer    #f            10 ,:immortal ,:none)
    (integer->char    1 integer->char    #f            12 ,:immortal ,:none)
    (string?          1 ustring?         #f            40 ,:immortal ,:none)
    (string-length    1 ustring-length:str #f           2 ,:immortal ,:none)
    (vector?          1 vector?          #f            41 ,:immortal ,:none)
    (vector-length    1 vector-length    #f            42 ,:immortal ,:none)
    (procedure?       1 procedure?       #f            43 ,:immortal ,:none)
    (eq?              2 eq?           ,fence-eq-imm?   14 ,:immortal ,:none)
    (eqv?             2 eqv?             #f            57 ,:immortal ,:none)
    (cons             2 cons             #f             0 ,:dead     ,:none)
    (set-car!         2 set-car!         #f            16 ,:dead     ,:car)
    (set-cdr!         2 set-cdr!         #f            17 ,:dead     ,:cdr)
    (+                2 +                ,fence-imm?    2 ,:immortal ,:none)
    (-                2 -                ,fence-imm?   18 ,:immortal ,:none)
    (*                2 *                #f            19 ,:immortal ,:none)
    (/                2 /                #f            20 ,:immortal ,:none)
    (quotient         2 quotient         #f            21 ,:immortal ,:none)
    (<                2 <                ,fence-imm?    3 ,:immortal ,:none)
    (<=               2 <=               ,fence-imm?   22 ,:immortal ,:none)
    (=                2 =                ,fence-imm?   23 ,:immortal ,:none)
    (>                2 >                ,fence-imm?   24 ,:immortal ,:none)
    (>=               2 >=               ,fence-imm?   25 ,:immortal ,:none)
    (make-string      2 make-ustring     #f            26 ,:dead     ,:none)
    (string-ref       2 ustring-ref:trusted ,fence-imm? 8 ,:string   ,:none)
    (string-set!      3 ustring-set!:trusted #f         3 ,:dead     ,:string)
    (make-vector      2 make-vector      #f            27 ,:dead     ,:none)
    (vector-ref       2 vector-ref       ,fence-imm?   28 ,:vector   ,:none)
    (char<?           2 char<?           ,char?        29 ,:immortal ,:none)
    (char<=?          2 char<=?          ,char?        30 ,:immortal ,:none)
    (char=?           2 char=?           ,char?        31 ,:immortal ,:none)
    (char>?           2 char>?           ,char?        32 ,:immortal ,:none)
    (char>=?          2 char>=?          ,char?        33 ,:immortal ,:none)
    (vector-set!      3 vector-set!      #f             0 ,:dead     ,:vector)
    (remainder        2 remainder        #f            34 ,:immortal ,:none))
  $minimal-integrable-procedures$)))

(define $r5rs-integrable-procedures$
  $r4rs-integrable-procedures$)

(define $usual-integrable-procedures$
  (let ((:globals  available:killer:globals)
        (:car      available:killer:car)
        (:cdr      available:killer:cdr)
        (:string   available:killer:string)
        (:vector   available:killer:vector)
        (:cell     available:killer:cell)
        (:io       available:killer:io)
        (:none     available:killer:none)     ; none of the above
        (:all      available:killer:all)      ; all of the above
        (:immortal available:killer:immortal) ; never killed
        (:dead     available:killer:dead)     ; never available
        )

;;   external     arity  internal    immediate   primcode  killed    kills cont
;;   name                name        predicate             by what
;;                                                         kind of
;;                                                         effect

  (append
  `(
    (larceny-break    0 break            #f             1 ,:dead     ,:all  #f)
    (.creg            0 creg             #f           106 ,:dead     ,:all  #f)
    (enable-interrupts 1 enable-interrupts #f           6 ,:dead     ,:all  #t)
    (disable-interrupts 0 disable-interrupts #f         7 ,:dead     ,:all  #t)

    ;; FIXME: these will eventually replace the string operations

    (make-ustring     2 make-ustring     #f            -1 ,:dead     ,:none)
    (ustring?         1 ustring?         #f            39 ,:immortal ,:none)
  ;;(ustring-length   1 ustring-length   #f            40 ,:immortal ,:none)
  ;;(ustring-ref      2 ustring-ref      ,fence-imm?    78 ,:string   ,:none)
  ;;(ustring-set!     3 ustring-set!     #f            -1 ,:dead     ,:string)
    (.ustring-length:str 1 ustring-length:str #f       -1 ,:immortal ,:none)
    (.ustring-ref:trusted 2 ustring-ref:trusted #f     -1 ,:string   ,:none)
    (.ustring-set!:trusted 3 ustring-set!:trusted #f   -1 ,:dead     ,:string)

    
    (typetag          1 typetag          #f             8 ,:dead     ,:none #f)
    (port?            1 port?            #f            13 ,:dead     ,:none #f)
    (structure?       1 structure?       #f            14 ,:dead     ,:none #f)
    (fixnum?          1 fixnum?          #f            23 ,:immortal ,:none #f)
    (flonum?          1 flonum?          #f            24 ,:immortal ,:none #f)
    (compnum?         1 compnum?         #f            21 ,:immortal ,:none #f)
    (fxlognot         1 fxlognot         #f            33 ,:immortal ,:none #f)
    (bytevector?      1 bytevector?      #f            43 ,:immortal ,:none #f)
    (bytevector-length 1 bytevector-length #f          44 ,:immortal ,:none #f)
    (bytevector-fill! 2 bytevector-fill! #f            45 ,:dead     ,:string #f)
    (make-bytevector  1 make-bytevector  #f            46 ,:dead     ,:none #f)
    (procedure-length 1 procedure-length #f            48 ,:dead     ,:none #f)
    (make-procedure   1 make-procedure   #f            49 ,:dead     ,:none #f)
    (.creg-set!       1 creg-set!        #f           107 ,:dead     ,:none #f)
    (typetag-set!     2 typetag-set! ,valid-typetag?   55 ,:dead     ,:all #f)
    (fxlogand         2 fxlogand         #f            71 ,:immortal ,:none #f)
    (fxlogior         2 fxlogior         #f            72 ,:immortal ,:none #f)
    (fxlogxor         2 fxlogxor         #f            73 ,:immortal ,:none #f)
    (fxlsh            2 fxlsh            #f            74 ,:immortal ,:none #f)
    (fxrsha           2 fxrsha           #f            75 ,:immortal ,:none #f)
    (fxrshl           2 fxrshl           #f            76 ,:immortal ,:none #f)
;   (rot              2 rot              #f            77 ,:immortal ,:none #f)
    (bytevector-ref   2 bytevector-ref   ,fence-imm?    82 ,:string   ,:none #f)
    (procedure-ref    2 procedure-ref    #f            83 ,:dead     ,:none #f)
    (sys$partial-list->vector 2 sys$partial-list->vector #f 90 ,:dead ,:all #f)
    (bytevector-set!  3 bytevector-set!  #f            92 ,:dead     ,:string #f)
    (procedure-set!   3 procedure-set!   #f            93 ,:dead     ,:all  #f)
    (bytevector-like? 1 bytevector-like? #f            94 ,:immortal ,:none #f)
    (vector-like?     1 vector-like?     #f            95 ,:immortal ,:none #f)
    (bytevector-like-ref 2 bytevector-like-ref ,fence-imm?  96 ,:string   ,:none #f)
    (bytevector-like-set! 3 bytevector-like-set! #f    97 ,:dead     ,:string #f)
    (sys$bvlcmp       2 sys$bvlcmp       #f            98 ,:dead     ,:all #f)
    (vector-like-ref  2 vector-like-ref  ,fence-imm?    99 ,:vector   ,:none #f)
    (vector-like-set! 3 vector-like-set! #f           100 ,:dead     ,:vector #f)
    (vector-like-length 1 vector-like-length #f       101 ,:immortal ,:none #f)
    (bytevector-like-length 1 bytevector-like-length #f 102 ,:immortal ,:none #f)
    (gc-counter       0 gc-counter       #f            108 ,:dead    ,:none #f)
    (major-gc-counter 0 major-gc-counter #f            109 ,:dead    ,:none #f)
    (.internal:machine-address 1 machine-address #f    110 ,:dead    ,:none #f)

    (most-positive-fixnum
                      0 most-positive-fixnum
                                         #f            200 ,:immortal ,:none #f)
    (most-negative-fixnum
                      0 most-negative-fixnum
                                         #f            201 ,:immortal ,:none #f)
    (fx+          2 fx+          ,fence-imm?    202 ,:immortal ,:none #f)
    (fx-          2 fx-          ,fence-imm?    203 ,:immortal ,:none #f)
    (fx--         1 fx--         #f            204 ,:immortal ,:none #f)
    (fx*          2 fx*          #f            205 ,:immortal ,:none #f)
    (fx=          2 fx=          ,fence-imm?    206 ,:immortal ,:none #f)
    (fx<          2 fx<          ,fence-imm?    207 ,:immortal ,:none #f)
    (fx<=         2 fx<=         ,fence-imm?    208 ,:immortal ,:none #f)
    (fx>          2 fx>          ,fence-imm?    209 ,:immortal ,:none #f)
    (fx>=         2 fx>=         ,fence-imm?    210 ,:immortal ,:none #f)
    (fxzero?      1 fxzero?      #f            211 ,:immortal ,:none #f)
    (fxpositive?  1 fxpositive?  #f            212 ,:immortal ,:none #f)
    (fxnegative?  1 fxnegative?  #f            213 ,:immortal ,:none #f)
;; FIXME: not implemented
;; FIXME: not implemented *where*?
;;    (fl+          2 +            #f            300 ,:immortal ,:none #f)
;;    (fl-          2 -            #f            301 ,:immortal ,:none #f)
;;    (fl--         1 --           #f            302 ,:immortal ,:none #f)
;;    (fl*          2 *            #f            303 ,:immortal ,:none #f)
;;    (fl=          2 =            #f            304 ,:immortal ,:none #f)
;;    (fl<          2 <            #f            305 ,:immortal ,:none #f)
;;    (fl<=         2 <=           #f            306 ,:immortal ,:none #f)
;;    (fl>          2 >            #f            307 ,:immortal ,:none #f)
;;    (fl>=         2 >=           #f            308 ,:immortal ,:none #f)

    ;; Temporary because they are used for bootstrapping

    ;; Added for CSE, representation analysis.

    (vector-length:vec 1 vector-length:vec #f          401 ,:immortal ,:none #f)
    (vector-ref:trusted 2 vector-ref:trusted ,fence-imm? 402 ,:vector   ,:none #f)
    (vector-set!:trusted 3 vector-set!:trusted #f      403 ,:dead     ,:vector #f)
    (car:pair         1 car:pair         #f            404 ,:car      ,:none #f)
    (cdr:pair         1 cdr:pair         #f            405 ,:cdr      ,:none #f)
    (=:fix:fix        2 =:fix:fix        ,fence-imm?    406 ,:immortal ,:none #f)
    (<:fix:fix        2 <:fix:fix        ,fence-imm?    407 ,:immortal ,:none #f)
    (<=:fix:fix       2 <=:fix:fix       ,fence-imm?    408 ,:immortal ,:none #f)
    (>=:fix:fix       2 >=:fix:fix       ,fence-imm?    409 ,:immortal ,:none #f)
    (>:fix:fix        2 >:fix:fix        ,fence-imm?    410 ,:immortal ,:none #f)

    (+:idx:idx        2 +:idx:idx        ,fence-imm?    500 ,:immortal ,:none #f)
    (+:fix:fix        2 +:fix:fix        ,fence-imm?    501 ,:immortal ,:none #t)
    (-:idx:idx        2 -:idx:idx        ,fence-imm?    502 ,:immortal ,:none #f)
    (-:fix:fix        2 -:fix:fix        ,fence-imm?    503 ,:immortal ,:none #t)
    ;; FIXME: The below is dubious, where does this comment come from?  What happens
    ;; in the native back-ends?
    ;;
    ;; FIXME: Not yet implemented in twobit.h, and code generating them
    ;; has been commented out in standard-C.imp2.sch
    ;;(+:exi:exi        2 +:exi:exi        #f             -1 ,:immortal ,:none #f)
    ;;(+:flo:flo        2 +:idx:idx        #f             -1 ,:immortal ,:none #f)
    ;;(=:flo:flo        2 =:flo:flo        #f             -1 ,:immortal ,:none #f)
    ;;(=:obj:flo        2 =:obj:flo        #f             -1 ,:immortal ,:none #f)
    ;;(=:flo:obj        2 =:flo:obj        #f             -1 ,:immortal ,:none #f)

    (--               1 --               #f            32 ,:immortal ,:none #t)
    (unspecified      0 unspecified      #f             3 ,:dead     ,:none #f)
    (undefined        0 undefined        #f             4 ,:dead     ,:none #f)

    )
  $r5rs-integrable-procedures$)))

;; This is actually used by Twobit now.
;; TODO: Move to whereever the other opcodes are defined.

(define $const/setreg                     ; const/setreg       const,k
  (make-mnemonic 'const/setreg))

;; misc

(define $cons     'cons)
(define $car:pair 'car)
(define $cdr:pair 'cdr)

;; eof
