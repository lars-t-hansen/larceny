;; Copyright 1991 William Clinger    -*- indent-tabs-mode: nil -*-
;;
;; Larceny -- target-specific information for Twobit's Flimflam back-end.
;; 2022-01-19 / lars.t.hansen@gmail.com

;; The maximum number of fixed arguments that may be followed by a rest
;; argument.  This limitation is removed by the macro expander.

(define @maxargs-with-rest-arg@ 30)

;; The number of MacScheme machine registers.

(define *nregs* 8)
(define *lastreg* (- *nregs* 1))

;; "Hardware" registers are not a concept in Flimflam.

(define *nhwregs* *nregs*)

;; For Flimflam, all registers are the same.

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

;; twobit does not use these accessors much but frequently assumes
;; things about the structure of the table.  see cgenv-initial in
;; pass4.aux.sch.

(define prim-arity cadr)                ; Not used anywhere
(define prim-opcodename caddr)
(define prim-immediate? cadddr)         ; Not used anywhere
(define (prim-primcode entry) (car (cddddr entry)))
;; effects-that-kill-result (cadr (cddddr entry))
;; effects that kill-available (caddr (cddddr entry))

(define (op1-primcode name)
  (prim-primcode (prim-entry-by-opcodename name)))

(define op2-primcode op1-primcode)
(define op3-primcode op1-primcode)

;; `smallint?` returns #t iff its argument will be represented as a
;; fixnum on the target machine.
;;
;; TODO: This definition is appropriate for 32-bit, but not for
;; 64-bit, where it will cause some pessimization in the generated
;; code.

(define smallint?
  (let* ((least (- (expt 2 29)))
         (greatest (- (- least) 1)))
    (lambda (x)
      (and (number? x)
           (exact? x)
           (integer? x)
           (<= least x greatest)))))

(define flimflam-imm?
  (let* ((least (- (expt 2 15)))
         (greatest (- (- least) 1)))
    (lambda (x)
      (and (number? x)
           (exact? x)
           (integer? x)
           (<= least x greatest)))))

(define (flimflam-eq-imm? x)
  ;; If this is extended to characters, then the instruction encoding
  ;; has to change, or the encoded character range will be smaller
  ;; than for flimflam-char-imm?.  Either way, the handling of the
  ;; immediate in pass5p2.sch will have to be aware of the instruction
  ;; being encoded.
  (or (flimflam-imm? x)
      (eq? x #t)
      (eq? x #f)
      (eq? x '())))

(define (flimflam-char-imm? x)
  (and (char? x)
       (< (char->integer x) 65536)))

(define (flimflam-typetag? x)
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
                      2 vector-ref:trusted
                                        ,flimflam-imm?  7 ,:vector   ,:none)
    (.vector-set!:trusted
                      3 vector-set!:trusted #f          1 ,:dead   ,:vector)
    (.vector-set!:trusted:nwb
                      3 vector-set!:trusted:nwb #f      2 ,:dead   ,:vector)
    (.string-length:str
                      1 string-length:str #f          17 ,:immortal ,:none)
    (.string-ref:trusted
                      2 string-ref:trusted #f          8 ,:string   ,:none)
    (.string-set!:trusted
                      3 string-set!:trusted
                                        ,flimflam-imm?  3 ,:dead  ,:string)

    ;; TODO: should support immediate index for bytevector-ref

    (.bytevector-like-length:bvl
                      1 bytevector-like-length:bvl #f  18 ,:immortal ,:none)
    (.bytevector-like-ref:trusted
                      2 bytevector-like-ref:trusted #f  9 ,:string   ,:none)
    (.bytevector-like-set!:trusted
                      3 bytevector-like-set!:trusted #f 4 ,:dead     ,:string)

    (.car:pair        1 car:pair         #f            19 ,:car      ,:none)
    (.cdr:pair        1 cdr:pair         #f            20 ,:cdr      ,:none)

    (.+:idx:idx       2 +:idx:idx     ,flimflam-imm?   10 ,:immortal ,:none)
    (.+:fix:fix       2 +:fix:fix     ,flimflam-imm?   11 ,:immortal ,:none)
    (.-:idx:idx       2 -:idx:idx     ,flimflam-imm?   12 ,:immortal ,:none)
    (.-:fix:fix       2 -:fix:fix     ,flimflam-imm?   13 ,:immortal ,:none)

    (.=:fix:fix       2 =:fix:fix     ,flimflam-imm?   35 ,:immortal ,:none)
    (.<:fix:fix       2 <:fix:fix     ,flimflam-imm?   36 ,:immortal ,:none)
    (.<=:fix:fix      2 <=:fix:fix    ,flimflam-imm?   37 ,:immortal ,:none)
    (.>=:fix:fix      2 >=:fix:fix    ,flimflam-imm?   38 ,:immortal ,:none)
    (.>:fix:fix       2 >:fix:fix     ,flimflam-imm?   39 ,:immortal ,:none)
    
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

    ;; TODO: iasn also has .bignum-add-step!, .bignum-subtract-step!,
    ;; and .bignum-multiply-step! in this table.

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
    (real?            1 real?            #f            29 ,:immortal ,:none)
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
    (string?          1 string?         #f            40 ,:immortal ,:none)
    (string-length    1 string-length:str #f           2 ,:immortal ,:none)
    (vector?          1 vector?          #f            41 ,:immortal ,:none)
    (vector-length    1 vector-length    #f            42 ,:immortal ,:none)
    (procedure?       1 procedure?       #f            43 ,:immortal ,:none)
    (eq?              2 eq?        ,flimflam-eq-imm?   14 ,:immortal ,:none)
    (eqv?             2 eqv?             #f            57 ,:immortal ,:none)
    (cons             2 cons             #f             0 ,:dead     ,:none)
    (set-car!         2 set-car!         #f            16 ,:dead     ,:car)
    (set-cdr!         2 set-cdr!         #f            17 ,:dead     ,:cdr)
    (+                2 +               ,flimflam-imm?  2 ,:immortal ,:none)
    (-                2 -               ,flimflam-imm? 18 ,:immortal ,:none)
    (*                2 *                #f            19 ,:immortal ,:none)
    (/                2 /                #f            20 ,:immortal ,:none)
    (quotient         2 quotient         #f            21 ,:immortal ,:none)
    (<                2 <               ,flimflam-imm?  3 ,:immortal ,:none)
    (<=               2 <=              ,flimflam-imm? 22 ,:immortal ,:none)
    (=                2 =               ,flimflam-imm? 23 ,:immortal ,:none)
    (>                2 >               ,flimflam-imm? 24 ,:immortal ,:none)
    (>=               2 >=              ,flimflam-imm? 25 ,:immortal ,:none)
    (make-string      2 make-string     #f            26 ,:dead     ,:none)
    (string-ref       2 string-ref:trusted
                                       ,flimflam-imm?   8 ,:string   ,:none)
    (string-set!      3 string-set!:trusted #f         3 ,:dead     ,:string)
    (make-vector      2 make-vector      #f            27 ,:dead     ,:none)
    (vector-ref       2 vector-ref      ,flimflam-imm? 28 ,:vector   ,:none)
    (char<?           2 char<?     ,flimflam-char-imm? 29 ,:immortal ,:none)
    (char<=?          2 char<=?    ,flimflam-char-imm? 30 ,:immortal ,:none)
    (char=?           2 char=?     ,flimflam-char-imm? 31 ,:immortal ,:none)
    (char>?           2 char>?     ,flimflam-char-imm? 32 ,:immortal ,:none)
    (char>=?          2 char>=?    ,flimflam-char-imm? 33 ,:immortal ,:none)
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

;;   external     arity  internal    immediate   primcode  killed    kills
;;   name                name        predicate             by what
;;                                                         kind of
;;                                                         effect

  (append
  `((typetag          1 typetag          #f            44 ,:dead     ,:none)
    (port?            1 port?            #f            45 ,:dead     ,:none)
    (structure?       1 structure?       #f            46 ,:dead     ,:none)
    (fixnum?          1 fixnum?          #f             7 ,:immortal ,:none)
    (flonum?          1 flonum?          #f            47 ,:immortal ,:none)
    (compnum?         1 compnum?         #f            48 ,:immortal ,:none)
    (fxlognot         1 fxlognot         #f            21 ,:immortal ,:none)
    (bytevector?      1 bytevector?      #f            49 ,:immortal ,:none)
    (bytevector-length 1 bytevector-length #f          50 ,:immortal ,:none)
    ;(bytevector-fill! 2 bytevector-fill! #f            55 ,:dead     ,:string)
    (make-bytevector  1 make-bytevector  #f            51 ,:dead     ,:none)
    (procedure-length 1 procedure-length #f            52 ,:dead     ,:none)
    (make-procedure   1 make-procedure   #f            53 ,:dead     ,:none)
    (typetag-set!     2 typetag-set! ,flimflam-typetag?  56 ,:dead     ,:all)
    (fxlogand         2 fxlogand         #f            40 ,:immortal ,:none)
    (fxlogior         2 fxlogior         #f            41 ,:immortal ,:none)
    (fxlogxor         2 fxlogxor         #f            42 ,:immortal ,:none)
    (fxlsh            2 fxlsh            #f            43 ,:immortal ,:none)
    (fxrsha           2 fxrsha           #f            44 ,:immortal ,:none)
    (fxrshl           2 fxrshl           #f            45 ,:immortal ,:none)
    (bytevector-ref   2 bytevector-ref ,flimflam-imm?  57 ,:string   ,:none)
    (procedure-ref    2 procedure-ref    #f            58 ,:dead     ,:none)
    (bytevector-set!  3 bytevector-set!  #f             5 ,:dead     ,:string)
    (procedure-set!   3 procedure-set!   #f             6 ,:dead     ,:all)
    (bytevector-like? 1 bytevector-like? #f            54 ,:immortal ,:none)
    (vector-like?     1 vector-like?     #f            55 ,:immortal ,:none)
    (bytevector-like-ref
                      2 bytevector-like-ref
                                      ,flimflam-imm?   59 ,:string   ,:none)
    (bytevector-like-set!
                      3 bytevector-like-set!
                                         #f             7 ,:dead     ,:string)
    (vector-like-ref  2 vector-like-ref
                                      ,flimflam-imm?   60 ,:vector   ,:none)
    (vector-like-set! 3 vector-like-set! #f             8 ,:dead     ,:vector)
    (vector-like-length
                      1 vector-like-length
                                         #f            56 ,:immortal ,:none)
    (bytevector-like-length
                      1 bytevector-like-length
                                         #f            57 ,:immortal ,:none)
    (most-positive-fixnum
                      0 most-positive-fixnum
                                         #f            58 ,:immortal ,:none)
    (most-negative-fixnum
                      0 most-negative-fixnum
                                         #f            59 ,:immortal ,:none)
    (fx+              2 fx+           ,flimflam-imm?   61 ,:immortal ,:none)
    (fx-              2 fx-           ,flimflam-imm?   62 ,:immortal ,:none)
    (fx--             1 fx--             #f            60 ,:immortal ,:none)
    (fx*              2 fx*              #f            63 ,:immortal ,:none)
    (fx=              2 fx=          ,flimflam-imm?    64 ,:immortal ,:none)
    (fx<              2 fx<          ,flimflam-imm?    65 ,:immortal ,:none)
    (fx<=             2 fx<=         ,flimflam-imm?    66 ,:immortal ,:none)
    (fx>              2 fx>          ,flimflam-imm?    67 ,:immortal ,:none)
    (fx>=             2 fx>=         ,flimflam-imm?    68 ,:immortal ,:none)
    (fxzero?          1 fxzero?          #f            69 ,:immortal ,:none)
    (fxpositive?      1 fxpositive?      #f            70 ,:immortal ,:none)
    (fxnegative?      1 fxnegative?      #f            71 ,:immortal ,:none)

    ;; Temporary because they are used for bootstrapping

    ;; Added for CSE, representation analysis.

    (vector-length:vec 1 vector-length:vec
                                         #f            16 ,:immortal ,:none)
    (vector-ref:trusted
                       2 vector-ref:trusted
                                       ,flimflam-imm?   7 ,:vector   ,:none)
    (vector-set!:trusted
                       3 vector-set!:trusted
                                         #f             1 ,:dead     ,:vector)
    (car:pair         1 car:pair         #f            19 ,:car      ,:none)
    (cdr:pair         1 cdr:pair         #f            20 ,:cdr      ,:none)
    (=:fix:fix        2 =:fix:fix    ,flimflam-imm?    35 ,:immortal ,:none)
    (<:fix:fix        2 <:fix:fix    ,flimflam-imm?    36 ,:immortal ,:none)
    (<=:fix:fix       2 <=:fix:fix   ,flimflam-imm?    37 ,:immortal ,:none)
    (>=:fix:fix       2 >=:fix:fix   ,flimflam-imm?    38 ,:immortal ,:none)
    (>:fix:fix        2 >:fix:fix    ,flimflam-imm?    39 ,:immortal ,:none)

    (+:idx:idx        2 +:idx:idx    ,flimflam-imm?    10 ,:immortal ,:none)
    (+:fix:fix        2 +:fix:fix    ,flimflam-imm?    11 ,:immortal ,:none)
    (-:idx:idx        2 -:idx:idx    ,flimflam-imm?    12 ,:immortal ,:none)
    (-:fix:fix        2 -:fix:fix    ,flimflam-imm?    13 ,:immortal ,:none)

    (--               1 --               #f            15 ,:immortal ,:none)
    (unspecified      0 unspecified      #f             5 ,:dead     ,:none)
    (undefined        0 undefined        #f             6 ,:dead     ,:none)

    (.flimflam-syscall 2 flimflam-syscall #f            1 ,:dead     ,:all)
    (.creg            0 creg             #f            74 ,:dead     ,:all)
    (.creg-set!       1 creg-set!        #f            75 ,:dead     ,:none)
    )
  $r5rs-integrable-procedures$)))

;; misc

(define $cons     'cons)
(define $car:pair 'car)
(define $cdr:pair 'cdr)

;; eof
