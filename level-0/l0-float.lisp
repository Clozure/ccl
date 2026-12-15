;;; -*- Mode: Lisp; Package: CCL -*-
;;;
;;; Copyright 1994-2009 Clozure Associates
;;;
;;; Licensed under the Apache License, Version 2.0 (the "License");
;;; you may not use this file except in compliance with the License.
;;; You may obtain a copy of the License at
;;;
;;;     http://www.apache.org/licenses/LICENSE-2.0
;;;
;;; Unless required by applicable law or agreed to in writing, software
;;; distributed under the License is distributed on an "AS IS" BASIS,
;;; WITHOUT WARRANTIES OR CONDITIONS OF ANY KIND, either express or implied.
;;; See the License for the specific language governing permissions and
;;; limitations under the License.
;;;
;;; level-0;l0-float.lisp

(in-package "CCL")

(eval-when (:compile-toplevel :execute)
  (require "NUMBER-MACROS")
  (require :number-case-macro) 
  (defconstant two^23 (ash 1 23))
  (defconstant single-float-pi (coerce pi 'single-float))
  (defconstant double-float-half-pi (/ pi 2))
  (defconstant single-float-half-pi (coerce (/ pi 2) 'single-float))
  (defconstant single-float-log2 0.6931472)                ; (log 2)
  (defconstant double-float-log2 0.6931471805599453d0)     ; (log 2.0d0)
  (defconstant double-float-log2^23 15.942385152878742d0)  ; (log (expt 2 23))
)

;;; used by float reader
(defun make-float-from-fixnums (hi lo exp sign &optional result)
  ;;(require-null-or-double-float-sym result)
  ;; maybe nuke all these require-types?
  ;;(setq hi (require-type hi 'fixnum))
  ;;(setq lo (require-type lo 'fixnum))
  ;;(setq exp (require-type exp 'fixnum))
  ;;(setq sign (require-type sign 'fixnum))
  (let ((the-float (or result (%make-dfloat))))
    (%make-float-from-fixnums the-float hi lo exp sign)
    the-float))


#+32-bit-target
(defun make-short-float-from-fixnums (significand biased-exp sign &optional result)
  (%make-short-float-from-fixnums (or result (%make-sfloat)) significand biased-exp sign))

#+64-bit-target
(defun make-short-float-from-fixnums (significand biased-exp sign)
  (declare (fixnum significand biased-exp sign))
  (host-single-float-from-unsigned-byte-32
   (logior
    (the fixnum (if (< sign 0) (ash 1 31) 0))
    (the fixnum (ash biased-exp IEEE-single-float-exponent-offset))
    (the fixnum (logand significand
                        (1- (ash 1 IEEE-single-float-hidden-bit)))))))

(defun float-sign (f1 &optional f2)
  "Return a floating-point number with the sign of F1 and the same
   absolute value and format as F2.  F2 defaults to (FLOAT 1 F1)."
  (flet ((sign-bit (f)
           (number-case f
             (double-float (%double-float-sign f))
             (short-float (%short-float-sign f)))))
    (declare (inline sign-bit))
    (let ((f1-sign (sign-bit f1)))
      (cond (f2 (if (eq f1-sign (sign-bit f2)) f2 (- f2)))
            ((typep f1 'double-float) (if f1-sign -1.0d0 1.0d0))
            (t (if f1-sign -1.0s0 1.0s0))))))

(defun %double-float-abs (n)
  (if (not (%double-float-sign n))
    n 
    (%%double-float-abs! n (%make-dfloat))))

#+32-bit-target
(defun %short-float-abs (n)
  (if (not (%short-float-sign n))
    n 
    (%%short-float-abs! n (%make-sfloat))))

(defun fixnum-decode-float (n)
  (etypecase n
    (double-float (%integer-decode-double-float n))))

(defun nan-or-infinity-p (n)
  (etypecase n
    (double-float (eq 2047 (%double-float-exp n)))
    (short-float (eq 255 (%short-float-exp n)))))

;;; Test the bits, not (/= x x): compares involving a NaN are not
;;; reliable on every target, and may trap.  arm64 and x86 have these
;;; in LAP.
#-(or arm64-target x86-target)
(defun %double-float-nan-p (n)
  (and (eq 2047 (%double-float-exp n))
       (multiple-value-bind (hi lo) (double-float-bits n)
         (or (logtest hi #xfffff) (not (eql lo 0))))))

#-(or arm64-target x86-target)
(defun %short-float-nan-p (n)
  (and (eq 255 (%short-float-exp n))
       (logtest (single-float-bits n) #x7fffff)))

(defun %double-float-infinity-p (n)
  (and (eq 2047 (%double-float-exp n))
       (multiple-value-bind (hi lo) (double-float-bits n)
         (and (not (logtest hi #xfffff)) (eql lo 0)))))

(defun %short-float-infinity-p (n)
  (and (eq 255 (%short-float-exp n))
       (not (logtest (single-float-bits n) #x7fffff))))

(defun infinity-p (n)
  (etypecase n
    (double-float (%double-float-infinity-p n))
    (short-float (%short-float-infinity-p n))))

#+32-bit-target
(defun fixnum-decode-short-float (float)
  (multiple-value-bind (high low)(%sfloat-hwords float)
    (let*  ((mantissa (%ilogior2 low (%ilsl 16 (%ilogand2 high #x007F))))
            (exp (%ilsr 7 (%ilogand2 high #x7F80))))
      (if (and (neq exp 0)(neq exp 255))(setq mantissa (%ilogior mantissa #x800000)))
      (values mantissa exp (%ilsr 15 high)))))

#+64-bit-target
(defun fixnum-decode-short-float (float)
  (let* ((bits (single-float-bits float)))
    (declare (fixnum bits))
    (let* ((mantissa (ldb (byte IEEE-single-float-mantissa-width
                                IEEE-single-float-mantissa-offset)
                          bits))
           (exp (ldb (byte IEEE-single-float-exponent-width
                           IEEE-single-float-exponent-offset)
                     bits))
           (sign (lsh bits -31)))
      (declare (fixnum mantissa exp sign))
      (unless (or (= exp 0) (= exp 255))
        (setq mantissa (logior mantissa (ash 1 IEEE-single-float-hidden-bit))))
      (values mantissa exp sign))))
                  
                   

#+32-bit-target
(defun integer-decode-double-float (n)
  (multiple-value-bind (hi lo exp sign)(%integer-decode-double-float n)
    ; is only 53 bits and positive so should be easy
    ;(values (logior (ash hi 28) lo) exp sign)))
    ; if denormalized, may fit in a fixnum
    ;; A zero exponent field (zero or subnormal) scales like 1.
    (setq exp (- (max exp 1)
                 (+ IEEE-double-float-mantissa-width IEEE-double-float-bias)))
    (if (< hi (ash 1 (1- target::fixnumshift))) ; aka 2
      (values (logior (ash hi 28) lo) exp sign)
      ; might fit in 1 word?
      (let ((big (%alloc-misc 2 target::subtag-bignum)))
        (make-big-53 hi lo big)
        (if (< hi #x1000000) (%normalize-bignum big))
        (values big exp sign)))))

#+64-bit-target
(defun integer-decode-double-float (n)
  (multiple-value-bind (hi lo exp sign)(%integer-decode-double-float n)
    ;; A zero exponent field (zero or subnormal) scales like 1.
    (setq exp (- (max exp 1)
                 (+ IEEE-double-float-mantissa-width IEEE-double-float-bias)))
    (values (logior (ash hi 28) lo) exp sign)))
    

;;; actually only called when magnitude bigger than a fixnum
#+32-bit-target
(defun %truncate-double-float (n)
  (multiple-value-bind (hi lo exp sign)(%integer-decode-double-float n)
    (if (< exp IEEE-double-float-bias) ; this is false in practice
      0
      (progn
        (setq exp (- exp (+ IEEE-double-float-mantissa-width IEEE-double-float-bias)))
        (if (eq sign 1)  ; positive
          (logior (ash hi (+ 28 exp))(ash lo exp))
          (if (<= exp 0) ; exp positive - negate before shift - else after
            (let ((poo (logior (ash hi (+ 28 exp))(ash lo exp))))
              (- poo))
            (let ((poo (logior (ash hi 28) lo)))
              (ash (- poo) exp))))))))

#+64-bit-target
(defun %truncate-double-float (n)
  (multiple-value-bind (mantissa exp sign) (integer-decode-float n)
    (* sign (ash mantissa exp))))



; actually only called when bigger than a fixnum
(defun %truncate-short-float (n)
  (multiple-value-bind (mantissa exp sign)(fixnum-decode-short-float n)
    (if (< exp IEEE-single-float-bias) ; is magnitude less than 1 - false in practice
      0
      (progn
        (setq exp (- exp (+ IEEE-single-float-mantissa-width IEEE-single-float-bias)))
        (ash (if (eq sign 0) mantissa (- mantissa)) exp)))))

(defun decode-float (n)
  "Return three values:
   1) a floating-point number representing the significand. This is always
      between 0.5 (inclusive) and 1.0 (exclusive).
   2) an integer representing the exponent.
   3) -1.0 or 1.0 (i.e. the sign of the argument.)"
  (number-case n
    (double-float
     (let* ((old-exp (%double-float-exp n))
            (sign (if (%double-float-sign n) -1.0d0 1.0d0)))    
       (if (eq 0 old-exp)
         (if (%double-float-zerop n)
           (values 0.0d0 0 sign)
           (let* ((val (%make-dfloat))
                  (zeros (dfloat-significand-zeros n)))
	     (%%double-float-abs! n val)
             (%%scale-dfloat! val (+ 2 double-float-decode-bias zeros) val) ; get it normalized
             (set-%double-float-exp val double-float-decode-bias)      ; then bash exponent
             (values val (- old-exp zeros double-float-decode-bias) sign)))
         (if (> old-exp IEEE-double-float-normal-exponent-max)
           (error "Can't decode NAN or infinity ~s" n)
           (let ((val (%make-dfloat)))
             (%%double-float-abs! n val)
             (set-%double-float-exp val double-float-decode-bias)
             (values val (- old-exp double-float-decode-bias) sign))))))
    (short-float
     (let* ((old-exp (%short-float-exp n))
            (sign (if (%short-float-sign n) -1.0s0 1.0s0)))
       (if (eq 0 old-exp)
         (if (%short-float-zerop n)
           (values 0.0s0 0 sign)
           #+32-bit-target
           (let* ((val (%make-sfloat))
                  (zeros (sfloat-significand-zeros n)))
	     (%%short-float-abs! n val)
             (%%scale-sfloat! val (+ 2 single-float-decode-bias zeros) val) ; get it normalized
             (set-%short-float-exp val single-float-decode-bias)      ; then bash exponent
             (values val (- old-exp zeros single-float-decode-bias) sign))
           #+64-bit-target
           (let* ((zeros (sfloat-significand-zeros n))
                  (val (%%scale-sfloat (%short-float-abs n)
				       (+ 2 single-float-decode-bias zeros))))
             (values (set-%short-float-exp val single-float-decode-bias)
                     (- old-exp zeros single-float-decode-bias) sign)))
         (if (> old-exp IEEE-single-float-normal-exponent-max)
           (error "Can't decode NAN or infinity ~s" n)
           #+32-bit-target
           (let ((val (%make-sfloat)))
             (%%short-float-abs! n val)
             (set-%short-float-exp val single-float-decode-bias)
             (values val (- old-exp single-float-decode-bias) sign))
           #+64-bit-target
	   (values (set-%short-float-exp (%short-float-abs n)
					 single-float-decode-bias)
		   (- old-exp single-float-decode-bias) sign)))))))

(defun scale-float (float integer)
  "Return the value (* float (expt (float 2 float) integer)), but with no
   unnecessary loss of precision or overflow."
  (unless (integerp integer) (setq integer (require-type integer 'integer)))
  (number-case float
    (double-float
     (let* ((f float)
            (n integer)
            (f-exp (%double-float-exp f)))
       ;; Scaling an infinity or a NaN leaves it as it is.
       (when (> f-exp IEEE-double-float-normal-exponent-max)
         (return-from scale-float f))
       (when (eq 0 f-exp)
         (when (%double-float-zerop f)
           (return-from scale-float f))
         ;; A denormal.  Make it normal, which is exact, and then scale,
         ;; well, normally.
         (setq f (%%scale-dfloat! f (+ IEEE-double-float-bias
                                       IEEE-double-float-digits)
                                  (%make-dfloat))
               n (- n IEEE-double-float-digits)
               f-exp (%double-float-exp f)))
       (let ((new-exp (+ f-exp n)))
         (cond ((<= new-exp (- IEEE-double-float-digits))
                (if (%double-float-sign f) -0.0d0 0.0d0))
               ((<= new-exp 0)          ;denormal result
                (let ((result (%make-dfloat)))
                  (%copy-double-float f result)
                  (set-%double-float-exp result 1) ;scale by f-exp - 1
                  (%%scale-dfloat! result (+ double-float-decode-bias new-exp)
                                   result)))
               ((<= new-exp IEEE-double-float-normal-exponent-max)
                (let ((new-float (%make-dfloat)))
                  (%copy-double-float f new-float)
                  (set-%double-float-exp new-float new-exp)
                  new-float))
               ((get-fpu-mode :overflow)
                (error (make-condition 'floating-point-overflow
                                       :operation 'scale-float
                                       :operands (list float integer))))
               ;; Overflow trap is off, return infinity of
               ;; appropriate sign.
               (t (double-float-from-bits (if (minusp f) #xFFF00000 #x7FF00000)
                                          0))))))
    (short-float
     (let* ((f float)
            (n integer)
            (f-exp (%short-float-exp f)))
       ;; Scaling an infinity or a NaN leaves it as it is.
       (when (> f-exp IEEE-single-float-normal-exponent-max)
         (return-from scale-float f))
       (when (eq 0 f-exp)
         (when (%short-float-zerop f)
           (return-from scale-float f))
         ;; A denormal.  Make it normal, which is exact, and then scale,
         ;; well, normally.
         (setq f #+32-bit-target
                 (%%scale-sfloat! f (+ IEEE-single-float-bias
                                       IEEE-single-float-digits)
                                  (%make-sfloat))
                 #+64-bit-target
                 (%%scale-sfloat f (+ IEEE-single-float-bias
                                      IEEE-single-float-digits))
               n (- n IEEE-single-float-digits)
               f-exp (%short-float-exp f)))
       (let ((new-exp (+ f-exp n)))
         (cond ((<= new-exp (- IEEE-single-float-digits))
                (if (%short-float-sign f) -0.0s0 0.0s0))
               ((<= new-exp 0)          ;denormal result
                #+32-bit-target
                (let ((result (%make-sfloat)))
                  (%copy-short-float f result)
                  (set-%short-float-exp result 1) ;scale by f-exp - 1
                  (%%scale-sfloat! result (+ single-float-decode-bias new-exp)
                                   result))
                #+64-bit-target
                (%%scale-sfloat (set-%short-float-exp f 1)
                                (+ single-float-decode-bias new-exp)))
               ((<= new-exp IEEE-single-float-normal-exponent-max)
                #+32-bit-target
                (let ((new-float (%make-sfloat)))
                  (%copy-short-float f new-float)
                  (set-%short-float-exp new-float new-exp)
                  new-float)
                #+64-bit-target
                (set-%short-float-exp f new-exp))
               ((get-fpu-mode :overflow)
                (error (make-condition 'floating-point-overflow
                                       :operation 'scale-float
                                       :operands (list float integer))))
               ;; Overflow trap is off, return infinity of
               ;; appropriate sign.
               (t (host-single-float-from-unsigned-byte-32
                   (if (minusp f) #xFF800000 #x7F800000)))))))))

(defun %copy-float (f)
  ;Returns a freshly consed float.  float can also be a macptr.
  (cond ((double-float-p f) (%copy-double-float f (%make-dfloat)))
        ((macptrp f)
         (let ((float (%make-dfloat)))
           (%copy-ptr-to-ivector f 0 float (* 4 target::double-float.value-cell) 8)
           float))
        (t (error "Illegal arg ~s to %copy-float" f))))

(defun float-precision (float)     ; not used - not in cltl2 index ?
  "Return a non-negative number of significant digits in its float argument.
  Will be less than FLOAT-DIGITS if denormalized or zero."
  (number-case float
     (double-float
      (if (eq 0 (%double-float-exp float))
        (if (not (%double-float-zerop float))
        ; denormalized
          (- IEEE-double-float-mantissa-width (dfloat-significand-zeros float))
          0)
        IEEE-double-float-digits))
     (short-float 
      (if (eq 0 (%short-float-exp float))
        (if (not (%short-float-zerop float))
        ; denormalized
          (- IEEE-single-float-mantissa-width (sfloat-significand-zeros float))
          0)
        IEEE-single-float-digits))))

;;; (round (* num (expt 2 shift)) den), rounding once even when SHIFT
;;; is negative.
(defun %round-scaled (num den shift)
  (if (minusp shift)
    (round num (ash den (- shift)))
    (round (ash num shift) den)))

(defun %double-float (number &optional result)
  (number-case number
    (double-float
     (if result 
       (%copy-double-float number result)
       number))
    (short-float
     (%short-float->double-float number (or result (%make-dfloat))))
    (fixnum (%fixnum-dfloat number (or result (%make-dfloat))))
    (bignum (%bignum-dfloat number result))
    (ratio (%double-float-ratio number result))))

(defun %double-float-ratio (number &optional result)
  (unless result (setq result (%make-dfloat)))
  (let* ((num (%numerator number))
         (den (%denominator number))
         (numlen (integer-length num))
         (denlen (integer-length den))
         (exp (- numlen denlen))
         (minusp (minusp num)))
    (if (and (<= numlen IEEE-double-float-digits)
             (<= denlen IEEE-double-float-digits))
      ;; Both convert exactly, so the quotient is rounded once.
      (with-stack-double-floats ((fnum num)
                                 (fden den))
        (%double-float/-2! fnum fden result))
      (if (>= exp 0)
        ;; 2^(exp-1) < |num/den| < 2^(exp+1).  Pick SHIFT such that
        ;; |num/den| * 2^shift is in [2^52, 2^53): if |num| < den*2^exp,
        ;; |num/den| is in the lower of those two binades, otherwise in
        ;; the upper.  Rounding it then yields the value INT in
        ;; [2^52, 2^53], which is 2^53 only when the rounding carried
        ;; out of the top bit.
        (let* ((num (if minusp (- num) num))
               (shift (if (< num (ash den exp))
                        (- IEEE-double-float-digits exp)
                        (- IEEE-double-float-mantissa-width exp)))
               (int (%round-scaled num den shift)))
          (when (> (integer-length int) IEEE-double-float-digits)
            ;; Carried to 2^53, which is 2^52 one binade up.
            (setq int (ash int -1))
            (decf shift))
          ;; The float's value is now +/-int * 2^-shift.
          (let ((new-exp (- (+ IEEE-double-float-digits
                               double-float-decode-bias)
                            shift)))
            (when (> new-exp IEEE-double-float-normal-exponent-max)
              (when (get-fpu-mode :overflow)
                (error (make-condition 'floating-point-overflow
                                       :operation 'float
                                       :operands (list number 1.0d0))))
              ;; The trap is masked, so make an infinity.
              (setq new-exp (1+ IEEE-double-float-normal-exponent-max)
                    int 0))
            (make-float-from-fixnums (ldb (byte 25 28) int)
                                     (ldb (byte 28 0) int)
                                     new-exp
                                     (if minusp -1 1)
                                     result)))
        ;; |num/den| < 1
        (float-rat-neg-exp num den (if minusp -1 1) result)))))

#+32-bit-target
(defun %short-float-ratio (number &optional result)
  (unless result (setq result (%make-sfloat)))
  (let* ((num (%numerator number))
         (den (%denominator number))
         (numlen (integer-length num))
         (denlen (integer-length den))
         (exp (- numlen denlen))
         (minusp (minusp num)))
    (if (and (<= numlen IEEE-single-float-digits)
             (<= denlen IEEE-single-float-digits))
      ;; Both convert exactly, so the quotient is rounded once.
      (target::with-stack-short-floats ((fnum num)
                                        (fden den))
        (%short-float/-2! fnum fden result))
      (if (>= exp 0)
        ;; See %double-float-ratio.  INT ends up in [2^23, 2^24).
        (let* ((num (if minusp (- num) num))
               (shift (if (< num (ash den exp))
                        (- IEEE-single-float-digits exp)
                        (- IEEE-single-float-mantissa-width exp)))
               (int (%round-scaled num den shift)))
          (when (> (integer-length int) IEEE-single-float-digits)
            ;; Carried to 2^24, which is 2^23 one binade up.
            (setq int (ash int -1))
            (decf shift))
          ;; The float's value is now +/-int * 2^-shift.
          (let ((new-exp (- (+ IEEE-single-float-digits
                               single-float-decode-bias)
                            shift)))
            (when (> new-exp IEEE-single-float-normal-exponent-max)
              (when (get-fpu-mode :overflow)
                (error (make-condition 'floating-point-overflow
                                       :operation 'float
                                       :operands (list number 1.0s0))))
              ;; The trap is masked, so make an infinity.
              (setq new-exp (1+ IEEE-single-float-normal-exponent-max)
                    int 0))
            (make-short-float-from-fixnums int new-exp
                                           (if minusp -1 1) result)))
        ;; |num/den| < 1
        (float-rat-neg-exp num den (if minusp -1 1) result t)))))

#+64-bit-target
(defun %short-float-ratio (number)
  (let* ((num (%numerator number))
         (den (%denominator number))
         (numlen (integer-length num))
         (denlen (integer-length den))
         (exp (- numlen denlen))
         (minusp (minusp num)))
    (if (and (<= numlen IEEE-single-float-digits)
             (<= denlen IEEE-single-float-digits))
      ;; Both convert exactly, so the quotient is rounded once.
      (/ (the short-float (%short-float num))
         (the short-float (%short-float den)))
      (if (>= exp 0)
        ;; See %double-float-ratio.  INT ends up in [2^23, 2^24).
        (let* ((num (if minusp (- num) num))
               (shift (if (< num (ash den exp))
                        (- IEEE-single-float-digits exp)
                        (- IEEE-single-float-mantissa-width exp)))
               (int (%round-scaled num den shift)))
          (when (> (integer-length int) IEEE-single-float-digits)
            ;; Carried to 2^24, which is 2^23 one binade up.
            (setq int (ash int -1))
            (decf shift))
          ;; The float's value is now +/-int * 2^-shift.
          (let ((new-exp (- (+ IEEE-single-float-digits
                               single-float-decode-bias)
                            shift)))
            (when (> new-exp IEEE-single-float-normal-exponent-max)
              (when (get-fpu-mode :overflow)
                (error (make-condition 'floating-point-overflow
                                       :operation 'float
                                       :operands (list number 1.0s0))))
              ;; The trap is masked, so make an infinity.
              (setq new-exp (1+ IEEE-single-float-normal-exponent-max)
                    int 0))
            (make-short-float-from-fixnums int new-exp (if minusp -1 1))))
        ;; |num/den| < 1
        (float-rat-neg-exp num den (if minusp -1 1) nil t)))))


#+32-bit-target
(defun %short-float (number &optional result)
  (number-case number
    (short-float
     (if result (%copy-short-float number result) number))
    (double-float
     (%double-float->short-float number (or result (%make-sfloat))))
    (fixnum
     (%fixnum-sfloat number (or result (%make-sfloat))))
    (bignum
     (%bignum-sfloat number (or result (%make-sfloat))))
    (ratio
     (%short-float-ratio number result))))

#+64-bit-target
(defun %short-float (number)
  (number-case number
    (short-float number)
    (double-float (%double-float->short-float number))
    (fixnum (%fixnum-sfloat number))
    (bignum (%bignum-sfloat number))
    (ratio (%short-float-ratio number))))


(defun float-rat-neg-exp (integer divisor sign &optional result short)
  (if (minusp sign)(setq integer (- integer)))       
  (let* ((integer-length (integer-length integer))
         ;; make sure we will have enough bits in the quotient
         ;; (and a couple extra for rounding)
         (shift-factor (+ (- (integer-length divisor) integer-length) (if short 28 60))) ; fix
         (scaled-integer integer))
    (if (plusp shift-factor)
      (setq scaled-integer (ash integer shift-factor))
      (setq divisor (ash divisor (- shift-factor)))  ; assume div > num
      )
    ;(pprint (list shift-factor scaled-integer divisor))
    (multiple-value-bind (quotient remainder)(floor scaled-integer divisor)
      (unless (zerop remainder) ; whats this - tells us there's junk below
        (setq quotient (logior quotient 1)))
      ;; why do it return 2 values?
      (values (float-and-scale-and-round sign quotient (- shift-factor)  short result)))))

(defun %bignum-dfloat (big &optional result)
  (let ((minusp (bignum-minusp big)))
    (flet
      ((doit (new-big)
         (let ((int-len (bignum-integer-length new-big)))
           ;; make-float-from-fixnums takes the 53-bit significand as a
           ;; 25-bit high part and a 28-bit low part.
           (if (> int-len IEEE-double-float-digits)
             (let* ((round-pos (- int-len IEEE-double-float-digits 1))
                    (hi (ldb (byte 25 (- int-len 25)) new-big))
                    (lo (ldb (byte 28 (- int-len IEEE-double-float-digits))
                             new-big)))
               (when (and (logbitp round-pos new-big) ;round bit
                          (or (%ilogbitp 0 lo)        ;oddp
                              ;; or more bits below round
                              (%i< (one-bignum-factor-of-two new-big)
                                   round-pos)))
                 (if (eq lo #xfffffff)
                   (setq hi (1+ hi) lo 0)
                   (setq lo (1+ lo)))
                 (when (%ilogbitp 25 hi) ;got bigger
                   (setq int-len (1+ int-len))
                   (let ((bit (%ilogbitp 0 hi)))
                     (setq hi (%ilsr 1 hi))
                     (setq lo (%ilsr 1 lo))
                     (when bit (setq lo (%ilogior #x8000000 lo))))))
               (when (> (+ double-float-decode-bias int-len)
                        IEEE-double-float-normal-exponent-max)
                 (when (get-fpu-mode :overflow)
                   (error (make-condition 'floating-point-overflow
                                          :operation 'float
                                          :operands (list big 1.0d0))))
                 ;; The trap is masked, so make an infinity.
                 (setq hi 0 lo 0
                       int-len (- (1+ IEEE-double-float-normal-exponent-max)
                                  double-float-decode-bias)))
               (make-float-from-fixnums hi lo (+ double-float-decode-bias
                                                 int-len)
                                        (if minusp -1 1) result))
             ;; Convert exactly. In practice, only reachable on 32-bit
             ;; targets: on 64-bit targets, any bignum will be longer
             ;; than 53 bits.
             (let* ((hi (ldb (byte 25 (- int-len 25)) new-big))
                    (lobits (min (- int-len 25) 28))
                    (lo (ldb (byte lobits (- int-len (+ lobits 25)))
                             new-big)))
               (when (< lobits 28) (setq lo (ash lo (- 28 lobits))))
               (make-float-from-fixnums hi lo (+ double-float-decode-bias
                                                 int-len)
                                        (if minusp -1 1) result))))))
      (with-one-negated-bignum-buffer big doit))))

(defun %bignum-sfloat #+32-bit-target (big &optional result)
                      #+64-bit-target (big)
  (let ((minusp (bignum-minusp big)))
    (flet
      ((doit (new-big)
         (let* ((int-len (bignum-integer-length new-big))
                (round-pos (- int-len IEEE-single-float-digits 1))
                (lo (ldb (byte IEEE-single-float-digits
                               (- int-len IEEE-single-float-digits))
                         new-big)))
           (when (and (logbitp round-pos new-big) ;round bit
                      (or (%ilogbitp 0 lo)        ;oddp
                          ;; or more bits below round
                          (%i< (one-bignum-factor-of-two new-big)
                               round-pos)))
             (setq lo (1+ lo))
             (when (%ilogbitp IEEE-single-float-digits lo) ;got bigger
               (setq int-len (1+ int-len))
               (setq lo (%ilsr 1 lo))))
           (when (> (+ single-float-decode-bias int-len)
                    IEEE-single-float-normal-exponent-max)
             (when (get-fpu-mode :overflow)
               (error (make-condition 'floating-point-overflow
                                      :operation 'float
                                      :operands (list big 1.0s0))))
             ;; The trap is masked, so make an infinity.
             (setq lo 0
                   int-len (- (1+ IEEE-single-float-normal-exponent-max)
                              single-float-decode-bias)))
           (make-short-float-from-fixnums lo (+ single-float-decode-bias
                                                int-len)
                                          (if minusp -1 1)
                                          #+32-bit-target result))))
      (with-one-negated-bignum-buffer big doit))))

(defun %fixnum-dfloat (fix &optional result)  
  (if (eq 0 fix) 
    (if result (%copy-double-float 0.0d0 result) 0.0d0)
    (progn
      (when (not result)(setq result (%make-dfloat)))
      ; it better return result
      (%int-to-dfloat fix result))))


#+32-bit-target
(defun %fixnum-sfloat (fix &optional result)
  (if (eq 0 fix)
    (if result (%copy-short-float 0.0s0 result) 0.0s0)
    (%int-to-sfloat! fix (or result (%make-sfloat)))))

#+64-bit-target
(defun %fixnum-sfloat (fix)
  (if (eq 0 fix)
    0.0s0
    (%int-to-sfloat fix)))

;;; Transcendental functions.
(defun sin (x)
  "Return the sine of NUMBER."
  (cond ((complexp x)
         (let* ((r (realpart x))
                (i (imagpart x)))
           (complex (* (sin r) (cosh i))
                    (* (cos r) (sinh i)))))
        ((or (typep x 'ratio)
             (> (abs x) two^23))
         (if (typep x 'double-float)
           (imagpart (%extended-cis x))
           (%short-float (imagpart (%extended-cis x)))))
        ((typep x 'double-float)
         (%double-float-sin! x (%make-dfloat)))
        (t
         #+32-bit-target
         (target::with-stack-short-floats ((sx x))
           (%single-float-sin! sx (%make-sfloat)))
         #+64-bit-target
         (%single-float-sin (%short-float x)))))

(defun cos (x)
  "Return the cosine of NUMBER."
  (cond ((complexp x)
         (let* ((r (realpart x))
                (i (imagpart x)))
           (complex (* (cos r) (cosh i))
                    (- (* (sin r) (sinh i))))))
        ((or (typep x 'ratio)
             (> (abs x) two^23))
         (if (typep x 'double-float)
           (realpart (%extended-cis x))
           (%short-float (realpart (%extended-cis x)))))
        ((typep x 'double-float)
         (%double-float-cos! x (%make-dfloat)))
        (t
         #+32-bit-target
         (target::with-stack-short-floats ((sx x))
           (%single-float-cos! sx (%make-sfloat)))
         #+64-bit-target
         (%single-float-cos (%short-float x)))))

(defun tan (x)
  "Return the tangent of NUMBER."
  (cond ((complexp x)
         (let ((r (realpart x))
               (i (imagpart x)))
           (if (zerop i)
             (complex (tan r) i)
             (let* ((tx (tan r))
                    (ty (tanh i))
                    (tx2 (* tx tx))
                    (d (1+ (* tx2 (* ty ty))))
                    (c (if (> (abs i) 20)
                         (* 2 (exp (- (abs i))))
                         (/ (cosh i)))))
               (complex (/ (* (* c c) tx) d)
                        (/ (* ty (1+ tx2)) d))))))
        ((or (typep x 'ratio)
             (> (abs x) two^23))
         (let ((c (%extended-cis x)))
           (if (typep x 'double-float)
             (/ (imagpart c) (realpart c))
             (%short-float (/ (imagpart c) (realpart c))))))
        ((typep x 'double-float)
         (%double-float-tan! x (%make-dfloat)))
        (t
         #+32-bit-target
         (target::with-stack-short-floats ((sx x))
           (%single-float-tan! sx (%make-sfloat)))
         #+64-bit-target
         (%single-float-tan (%short-float x))
         )))


;;; Helper function for sin/cos/tan for ratio or large arguments
;;; (Will become inaccurate for ridiculously large arguments though)
;;; Does not assume that float library returns accurate values for large arguments
;;; (many don't)

;;; hexdecimal representations of pi at various precisions
(defconstant pi-vector
  #(#x3243F6A8885A308D313198A2E0
    #x3243F6A8885A308D313198A2E03707344A4093822299F31D008
    #x3243F6A8885A308D313198A2E03707344A4093822299F31D0082EFA98EC4E6C89452821E638D
    #x3243F6A8885A308D313198A2E03707344A4093822299F31D0082EFA98EC4E6C89452821E638D01377BE5466CF34E90C6CC0AC
    #x3243F6A8885A308D313198A2E03707344A4093822299F31D0082EFA98EC4E6C89452821E638D01377BE5466CF34E90C6CC0AC29B7C97C50DD3F84D5B5B5470
    #x3243F6A8885A308D313198A2E03707344A4093822299F31D0082EFA98EC4E6C89452821E638D01377BE5466CF34E90C6CC0AC29B7C97C50DD3F84D5B5B54709179216D5D98979FB1BD1310B
    #x3243F6A8885A308D313198A2E03707344A4093822299F31D0082EFA98EC4E6C89452821E638D01377BE5466CF34E90C6CC0AC29B7C97C50DD3F84D5B5B54709179216D5D98979FB1BD1310BA698DFB5AC2FFD72DBD01ADFB
    #x3243F6A8885A308D313198A2E03707344A4093822299F31D0082EFA98EC4E6C89452821E638D01377BE5466CF34E90C6CC0AC29B7C97C50DD3F84D5B5B54709179216D5D98979FB1BD1310BA698DFB5AC2FFD72DBD01ADFB7B8E1AFED6A267E96BA7C9045
    #x3243F6A8885A308D313198A2E03707344A4093822299F31D0082EFA98EC4E6C89452821E638D01377BE5466CF34E90C6CC0AC29B7C97C50DD3F84D5B5B54709179216D5D98979FB1BD1310BA698DFB5AC2FFD72DBD01ADFB7B8E1AFED6A267E96BA7C9045F12C7F9924A19947B3916CF70
    #x3243F6A8885A308D313198A2E03707344A4093822299F31D0082EFA98EC4E6C89452821E638D01377BE5466CF34E90C6CC0AC29B7C97C50DD3F84D5B5B54709179216D5D98979FB1BD1310BA698DFB5AC2FFD72DBD01ADFB7B8E1AFED6A267E96BA7C9045F12C7F9924A19947B3916CF70801F2E2858EFC16636920D871
    #x3243F6A8885A308D313198A2E03707344A4093822299F31D0082EFA98EC4E6C89452821E638D01377BE5466CF34E90C6CC0AC29B7C97C50DD3F84D5B5B54709179216D5D98979FB1BD1310BA698DFB5AC2FFD72DBD01ADFB7B8E1AFED6A267E96BA7C9045F12C7F9924A19947B3916CF70801F2E2858EFC16636920D871574E69A458FEA3F4933D7E0D9
    #x3243F6A8885A308D313198A2E03707344A4093822299F31D0082EFA98EC4E6C89452821E638D01377BE5466CF34E90C6CC0AC29B7C97C50DD3F84D5B5B54709179216D5D98979FB1BD1310BA698DFB5AC2FFD72DBD01ADFB7B8E1AFED6A267E96BA7C9045F12C7F9924A19947B3916CF70801F2E2858EFC16636920D871574E69A458FEA3F4933D7E0D95748F728EB658718BCD588215
    #x3243F6A8885A308D313198A2E03707344A4093822299F31D0082EFA98EC4E6C89452821E638D01377BE5466CF34E90C6CC0AC29B7C97C50DD3F84D5B5B54709179216D5D98979FB1BD1310BA698DFB5AC2FFD72DBD01ADFB7B8E1AFED6A267E96BA7C9045F12C7F9924A19947B3916CF70801F2E2858EFC16636920D871574E69A458FEA3F4933D7E0D95748F728EB658718BCD5882154AEE7B54A41DC25A59B59C30D
    #x3243F6A8885A308D313198A2E03707344A4093822299F31D0082EFA98EC4E6C89452821E638D01377BE5466CF34E90C6CC0AC29B7C97C50DD3F84D5B5B54709179216D5D98979FB1BD1310BA698DFB5AC2FFD72DBD01ADFB7B8E1AFED6A267E96BA7C9045F12C7F9924A19947B3916CF70801F2E2858EFC16636920D871574E69A458FEA3F4933D7E0D95748F728EB658718BCD5882154AEE7B54A41DC25A59B59C30D5392AF26013C5D1B023286085
    #x3243F6A8885A308D313198A2E03707344A4093822299F31D0082EFA98EC4E6C89452821E638D01377BE5466CF34E90C6CC0AC29B7C97C50DD3F84D5B5B54709179216D5D98979FB1BD1310BA698DFB5AC2FFD72DBD01ADFB7B8E1AFED6A267E96BA7C9045F12C7F9924A19947B3916CF70801F2E2858EFC16636920D871574E69A458FEA3F4933D7E0D95748F728EB658718BCD5882154AEE7B54A41DC25A59B59C30D5392AF26013C5D1B023286085F0CA417918B8DB38EF8E79DCB
    #x3243F6A8885A308D313198A2E03707344A4093822299F31D0082EFA98EC4E6C89452821E638D01377BE5466CF34E90C6CC0AC29B7C97C50DD3F84D5B5B54709179216D5D98979FB1BD1310BA698DFB5AC2FFD72DBD01ADFB7B8E1AFED6A267E96BA7C9045F12C7F9924A19947B3916CF70801F2E2858EFC16636920D871574E69A458FEA3F4933D7E0D95748F728EB658718BCD5882154AEE7B54A41DC25A59B59C30D5392AF26013C5D1B023286085F0CA417918B8DB38EF8E79DCB0603A180E6C9E0E8BB01E8A3E
    #x3243F6A8885A308D313198A2E03707344A4093822299F31D0082EFA98EC4E6C89452821E638D01377BE5466CF34E90C6CC0AC29B7C97C50DD3F84D5B5B54709179216D5D98979FB1BD1310BA698DFB5AC2FFD72DBD01ADFB7B8E1AFED6A267E96BA7C9045F12C7F9924A19947B3916CF70801F2E2858EFC16636920D871574E69A458FEA3F4933D7E0D95748F728EB658718BCD5882154AEE7B54A41DC25A59B59C30D5392AF26013C5D1B023286085F0CA417918B8DB38EF8E79DCB0603A180E6C9E0E8BB01E8A3ED71577C1BD314B2778AF2FDA5
    ))

(defun %extended-cis (x)
  (let (size pi-size)
    (typecase x
      (integer (setq size (1- (integer-length (abs x)))))
      (ratio (setq size (- (integer-length (abs (numerator x)))
                           (integer-length (denominator x)))))
      (float (multiple-value-bind (mantissa exponent sign)
                                  (integer-decode-float x)
               (setq size (+ (1- (integer-length mantissa)) exponent))
               (setq x (* sign mantissa (expt 2 exponent))))))
    (setq pi-size (ceiling (+ size 64) 100))
    (cond ((< pi-size 1) (setq pi-size 1))
          ((> pi-size 17) (setq pi-size 17)))
    (let* ((2pi-approx (/ (aref pi-vector (1- pi-size))
                          (ash 1 (1- (* 100 pi-size)))))
           (reduced-x (rem x 2pi-approx))
           (x0 (float reduced-x 1.0d0))
           (x1 (- reduced-x (rational x0))))
      (* (cis x0) (cis (float x1 1.0d0))))))


;;; Multiply by i (with additional optional scale factor)
;;; Does the "right thing" with minus zeroes (see CLTL2)
(defun i* (number &optional (scale 1))
  (complex (* (- scale) (imagpart number))
           (* scale (realpart number))))

;;; complex atanh
(defun %complex-atanh (z)
  (let* ((rx (realpart z))
         (ix (imagpart z))
         (sign (typecase rx
                 (double-float (%double-float-sign rx))
                 (short-float (%short-float-sign rx))
                 (t (minusp rx))))
         (x rx)
         (y ix)
         (y1 (abs y))
         ra ia)
    ;; following code requires non-negative x
    (when sign
      (setf x (- x))
      (setf y (- y)))
    (cond ((> (max x y1) 1.8014399e+16)
           ;; large value escape
           (setq ra (if (> x y1)
                      (let ((r (/ y x)))
                        (/ (/ x) (1+ (* r r))))
                      (let ((r (/ x y)))
                        (/ (/ r y) (1+ (* r r))))))
           (setq ia (typecase y
                      (double-float (float-sign y double-float-half-pi))
                      (single-float (float-sign y single-float-half-pi))
                      (t (if (minusp y) #.(- single-float-half-pi) single-float-half-pi)))))
          ((= x 1)
           (cond ((< y1 1e-9)
                  (setq ra (/ (- (if (typep y 'double-float) double-float-log2 single-float-log2)
                                 (log-e y1))
                              2))
                  (setq ia (/ (if (minusp y) (atan -2 y) (atan 2 (- y))) 2)))
                 (t
                  (setq ra (/ (log1+ (/ 4 (* y y))) 4))
                  (setq ia (/ (atan (/ 2 y) -1) 2)))))
          ((and (< y1 1)
                (< 0.5 x 2))
           (let ((x-1 (- x 1))
                 (x+1 (+ x 1))
                 (y2 (* y y)))
             (setq ra (/ (log-e (/ (+ (* x-1 x-1) y2) (+ (* x+1 x+1) y2))) -4))
             (setq ia (/ (atan (* 2 y) (- 1 (+ (* x x) y2))) 2))))
           (t
           (let ((r2 (+ (* x x) (* y y))))
             (setq ra (/ (log1+ (/ (* -4 x) (1+ (+ (* 2 x) r2)))) -4))
             (setq ia (/ (atan (* 2 y) (- 1 r2)) 2)))))
    ;; fixup signs, with special case for real arguments
    (cond (sign
           (setq ra (- ra))
           (when (typep z 'complex)
             (setq ia (- ia))))
          (t
           (unless (typep z 'complex)
             (setq ia (- ia)))))
    (complex ra ia)))

(defun atan (y &optional (x nil x-p))
  "Return the arc tangent of Y if X is omitted or Y/X if X is supplied."
  (cond (x-p
         (cond ((or (typep x 'double-float)
                    (typep y 'double-float))
                (with-stack-double-floats ((dy y)
                                           (dx x))
                  (%df-atan2 dy dx)))
               (t
                (when (and (rationalp x) (rationalp y))
                  ;; rescale arguments so that the maximum absolute value is 1
                  (let ((x1 (abs x)) (y1 (abs y)))
                    (cond ((> y1 x1)
                           (setf x (/ x y1))
                           (setf y (signum y)))
                          ((not (zerop x))
                           (setf y (/ y x1))
                           (setf x (signum x))))))
                #+32-bit-target
                (target::with-stack-short-floats ((sy y)
                                                  (sx x))
                  (%sf-atan2! sy sx))
                #+64-bit-target
                (%sf-atan2 (%short-float y) (%short-float x)))))
        ((typep y 'double-float)
         (%double-float-atan! y (%make-dfloat)))
        ((typep y 'single-float)
         #+32-bit-target
         (%single-float-atan! y (%make-sfloat))
         #+64-bit-target
         (%single-float-atan y))
        ((typep y 'rational)
         (cond ((<= (abs y) most-positive-short-float)
                #+32-bit-target
                (target::with-stack-short-floats ((sy y))
                  (%single-float-atan! sy (%make-sfloat)))
                #+64-bit-target
                (%single-float-atan (%short-float y)))
               ((minusp y)
                #.(- single-float-half-pi))
               (t
                single-float-half-pi)))
        (t
         (let ((r (realpart y))
               (i (imagpart y)))
           (if (zerop i)
             (complex (atan r) i)
             (i* (%complex-atanh (complex (- i) r)) -1))))))



(defun log (x &optional (b nil b-p))
  "Return the logarithm of NUMBER in the base BASE, which defaults to e."
  (if b-p
    (if (zerop b)
      (if (zerop x)
        (report-bad-arg x '(not (satisfies zerop) ))
        ;; ** CORRECT THE CONTAGION for complex args **
        (+ 0 (* x b)))
      ;; do the float/rational contagion before the division
      ;; but take care with negative zeroes
      (let ((x1 (realpart x))
            (b1 (realpart b)))
        (if (and (typep x1 'float)
                 (typep b1 'float))
          (/ (log-e (* x (float 1.0 b1)))
             (log-e (* b (float 1.0 x1))))
          (let ((r (/ (cond ((typep x 'rational)
                             (%rational-log x 1.0d0))
                            ((typep x1 'rational)
                             (%rational-complex-log x 1.0d0))
                            (t
                             (log-e (* x 1.0d0))))
                      (cond ((typep b 'rational)
                             (%rational-log b 1.0d0))
                            ((typep b1 'rational)
                             (%rational-complex-log b 1.0d0))
                            (t
                             (log-e (* b 1.0d0)))))))
            (cond ((or (typep x1 'double-float)
                       (typep b1 'double-float))
                   r)
                  ((complexp r)
                   (complex (%short-float (realpart r))
                            (%short-float (imagpart r))))
                  (t
                   (%short-float r)))))))
    (log-e x)))



(defun log-e (x)
   (cond
     ((typep x 'double-float)
      (if (%double-float-sign x)
        (with-stack-double-floats ((dx x))
          (complex (%double-float-log! (%%double-float-abs! dx dx) (%make-dfloat)) pi))
        (%double-float-log! x (%make-dfloat))))
    ((typep x 'short-float)
     #+32-bit-target
     (if (%short-float-sign x)
       (target::with-stack-short-floats ((sx x))
         (complex (%single-float-log! (%%short-float-abs! sx sx) (%make-sfloat))
                  single-float-pi))
       (%single-float-log! x (%make-sfloat)))
     #+64-bit-target
     (if (%short-float-sign x)
       (complex (%single-float-log (%short-float-abs (%short-float x)))
                single-float-pi)
       (%single-float-log (%short-float x))))
    ((typep x 'complex)
     (if (typep (realpart x) 'rational)
       (%rational-complex-log x 1.0s0)
       ;; take care that intermediate results do not overflow/underflow:
       ;; pre-scale argument by an appropriate power of two;
       ;; we only need to scale for very large and very small values -
       ;;  hence the various 'magic' numbers (values may not be too
       ;;  critical but do depend on the sqrt update to fix abs's operation)
       (let ((m (max (abs (realpart x))
                     (abs (imagpart x))))
             (log-s 0)
             (s 1))
         (if (typep m 'short-float)
           (let ((expon (- (%short-float-exp m) single-float-decode-bias)))
             (cond ((> expon 126)
                    (setq log-s double-float-log2^23)
                    (setq s #.(ash 1 23)))
                   ((< expon -124)
                    (setq log-s #.(- double-float-log2^23))
                    (setq s #.(/ 1.0s0 (ash 1 23))))))
           (let ((expon (- (%double-float-exp m) double-float-decode-bias)))
             (cond ((> expon 1022)
                    (setq log-s double-float-log2^23)
                    (setq s #.(ash 1 23)))
                   ((< expon -1020)
                    (setq log-s #.(- double-float-log2^23))
                    (setq s #.(/ 1.0d0 (ash 1 23)))))))
         (if (eql s 1)
           (complex (log-abs x) (phase x))
           (let ((temp (log-abs (/ x s))))
             (complex (float (+ log-s temp) temp) (phase x)))))))
    (t
     (%rational-log x 1.0s0))))

;;; helpers for rational log
(defun %rational-log (x prototype)
  (cond ((minusp x)
         (complex (%rational-log (- x) prototype)
                  (if (typep prototype 'short-float)
                    single-float-pi
                    pi)))
        ((bignump x)
         ;(let* ((base1 3)
         ;       (guess (floor (1- (integer-length x))
         ;                     (log base1 2)))
         ;       (guess1 (* guess (log-e base1))))
         ;  (+ guess1 (log-e (/ x (expt base1 guess)))))
         ; Using base1 = 2 is *much* faster. Was there a reason for 3?
         (let* ((guess (1- (integer-length x)))
                (guess1 (* guess double-float-log2)))
           (float (+ guess1 (log-e (float (/ x (ash 1 guess)) 1.0d0))) prototype)))
        ((and (ratiop x)
              ;; Rational arguments near +1 can be specified with great precision: don't lose it
              (cond ((< 0.5 x 3)
                     (log1+ (float (- x 1) prototype)))
                    (
                     ;; Escape out small values as well as large
                     (or (> x most-positive-short-float)
                         (< x least-positive-normalized-short-float))
                     ;; avoid loss of precision due to subtracting logs of numerator and denominator
                     (let* ((n (%numerator x))
                            (d (%denominator x))
                            (sn (1- (integer-length n)))
                            (sd (1- (integer-length d))))
                       (float (+ (* (- sn sd) double-float-log2)
                                 (- (log1+ (float (1- (/ n (ash 1 sn))) 1.0d0))
                                    (log1+ (float (1- (/ d (ash 1 sd))) 1.0d0))))
                              prototype))))))
        ((typep prototype 'short-float)
         #+32-bit-target
         (target::with-stack-short-floats ((sx x))
           (%single-float-log! sx (%make-sfloat)))
         #+64-bit-target
         (%single-float-log (%short-float x)))
        (t
         (with-stack-double-floats ((dx x))
           (%double-float-log! dx (%make-dfloat))))))

;;; (log1+ x) = (log (1+ x))
;;; but is much more precise near x = 0
(defun log1+ (x)
  ;;(cond ((typep x 'complex)
  ;;      (let ((r (realpart x))
  ;;            (i (imagpart x)))
  ;;        (if (and (< (abs r) 0.5)
  ;;                 (< (abs i) 3))
  ;;          (let* ((n (+ (* r (+ 2 r)) (* i i)))
  ;;                 (d (1+ (sqrt (1+ n)))))
  ;;            (complex (log1+ (/ n d)) (atan i (1+ r))))
  ;;         (log (1+ x)))))
  ;;     (t
  (if (and (typep x 'ratio)
           (< -0.5 x 2))
    (setq x (%short-float x)))
  (let ((y (1+ x)))
    (if (eql y x)
      (log-e y)
      (let ((e (1- y)))
        (if (zerop e)
          (* x 1.0)
          (- (log-e y) (/ (- e x) y)))))))

;;; helper for complex log
;;; uses more careful approach when (abs x) is near 1
(defun log-abs (x)
  (let ((a (abs x)))
    (if (< 0.5 a 3)
      (let* ((r (realpart x))
             (i (imagpart x))
             (n (if (> (abs r) (abs i))
                  (+ (* (1+ r) (1- r)) (* i i))
                  (+ (* r r) (* (1+ i) (1- i))))))
        (log1+ (/ n (1+ a))))
      (log-e a))))

(defun %rational-complex-log (x prototype &aux ra ia)
  (let* ((rx (realpart x))
         (ix (imagpart x))
         (x (abs rx))
         (y (abs ix)))
    (if (> y x)
      (let ((r (float (/ rx y) 1.0d0)))
        (setq ra (+ (%rational-log y 1.0d0)
                    (/ (log1+ (* r r)) 2)))
        (setq ia (atan (if (minusp ix) -1.0d0 1.0d0) r)))
      (let ((r (float (/ ix x) 1.0d0)))
        (setq ra (+ (%rational-log x 1.0d0)
                    (/ (log1+ (* r r)) 2)))
        (setq ia (atan r (if (minusp rx) -1.0d0 1.0d0)))))
    (if (typep prototype 'short-float)
      (complex (%short-float ra) (%short-float ia))
      (complex ra ia))))

(defun exp (x)
  "Return e raised to the power NUMBER."
  (typecase x
    (complex (* (exp (realpart x)) (cis (imagpart x))))
    (double-float (%double-float-exp! x (%make-dfloat)))
    (t
     (if (and (typep x 'rational)
              (< x -104))
       0.0s0
       #+32-bit-target
       (target::with-stack-short-floats ((sx x))
         (%single-float-exp! sx (%make-sfloat)))
       #+64-bit-target
       (%single-float-exp (%short-float x))))))


(defun positive-realpart-p (n)
  (> (realpart n) 0))

;;; B is a float and E is a negative integer.
;;;
;;; (/ 1 (%integer-power b (- e))) fails when b^-e overflows even
;;; though b^e is representable as a subnormal (issue #546).  Use it
;;; only when the exponent of B shows that b^-e stays finite and
;;; normal; otherwise, call pow/powf.
(defun %negative-integer-power (b e)
  (let* ((n (- e))
         ;; Converting a huge exponent to a float loses its parity,
         ;; so decide the sign of a pow result here.
         (negate (and (minusp (float-sign b)) (oddp n))))
    (flet ((fix-sign (r)
             (float-sign (if negate -1d0 1d0) r)))
      ;; When |b| /= 1, any e <= -2^64 makes the result 0 or infinity,
      ;; so clamping changes only the parity, which we saved as negate.
      (setq e (max e #.(- (expt 2 64))))
      (etypecase b
        (double-float
         ;; For normal b, 2^u <= |b| < 2^(u+1).
         (let ((u (- (%double-float-exp b) IEEE-double-float-bias)))
           (if (and (<= (* n (1+ u)) 1023)  ; |b^n| < 2^1023: can't overflow
                    (>= (* n u) -1021))     ; |b^n| >= 2^-1021: stays normal
             (/ 1 (%integer-power b n))
             (fix-sign (with-stack-double-floats ((b1 b) (e1 e))
                         (%double-float-expt! b1 e1 (%make-dfloat)))))))
        (short-float
         (let ((u (- (%short-float-exp b) IEEE-single-float-bias)))
           (if (and (<= (* n (1+ u)) 127)   ; |b^n| < 2^127: can't overflow
                    (>= (* n u) -125))      ; |b^n| >= 2^-125: stays normal
             (/ 1 (%integer-power b n))
             (fix-sign
              #+32-bit-target
              (target::with-stack-short-floats ((b1 b) (e1 e))
                (%single-float-expt! b1 e1 (%make-sfloat)))
              #+64-bit-target
              (%single-float-expt b (%short-float e))))))))))

;;; The same idea, for a complex float B.  When log2 |b^-e| shows that
;;; b^-e and its reciprocal are both finite and normal, compute the
;;; reciprocal of b^-e as usual.  Otherwise, raise 1/b to the power
;;; -e: that is less accurate, but it is used only where the usual way
;;; fails.
(defun %complex-negative-integer-power (b e)
  (let* ((n (- e))
         (a (abs b)))
    (if (or (nan-or-infinity-p a)
            (zerop a)
            ;; log2 |b^n|.  When |b| /= 1, any n > 2^64 makes it too big.
            (let ((l (* (min n #.(expt 2 64)) (log a 2))))
              (if (typep a 'double-float)
                (<= -1021 l 1022)
                (<= -125 l 126))))
      (/ 1 (%integer-power b n))
      (%integer-power (/ b) n))))

;;; (It may be possible to do something with rational exponents, e.g. so that
;;;       (expt x 1/2) == (sqrt x)
;;;       (expt x 3/2) == (expt (sqrt x) 3)      ** NOT (sqrt (expt x 3)) !! **
;;;                      or (* x (sqrt x))
;;;       (expt x 1/8) == (sqrt (sqrt (sqrt x)))
;;;    even, in the case of rational x, returning a rational result if possible.)
;;;
(defun expt (b e)
  "Return BASE raised to the POWER."
  (cond ((zerop e) (1+ (* b e)))
	((integerp e)
         #-arm64-target
         (if (minusp e)
           (cond ((floatp b) (%negative-integer-power b e))
                 ((and (complexp b) (floatp (realpart b)))
                  (%complex-negative-integer-power b e))
                 (t (/ 1 (%integer-power b (- e)))))
           (%integer-power b e))
         ;; arm64: an overflow in %INTEGER-POWER's repeated multiplication is
         ;; invisible without a poll, so (expt x 2) quietly returns infinity
         ;; where PPC and x86 signal.  Those two catch it with a HARDWARE trap
         ;; -- PPC's %set-fpscr-control does `mtfsf #xff', putting the enable
         ;; bits in the real FPSCR, and ppc-exceptions.c:1297 fields the
         ;; SIGFPE.  AArch64 defines the same enables (FPCR.IOE/DZE/OFE/UFE/
         ;; IXE) but implementing them is OPTIONAL, and they are RAZ/WI on the
         ;; part this was measured on, so there is no trap to take.  Poll the
         ;; cumulative FPSR flags instead -- the same checkpoint architecture
         ;; the #_pow path already uses via %FFI-EXCEPTION-STATUS.
         ;;
         ;; Float bases only: integer and rational exponentiation cannot raise
         ;; an fp exception and must not pay for the check.
         #+arm64-target
         (if (not (floatp b))
           (if (minusp e)
             (if (and (complexp b) (floatp (realpart b)))
               (%complex-negative-integer-power b e)
               (/ 1 (%integer-power b (- e))))
             (%integer-power b e))
           (progn
             (%fp-begin-inline-check)
             (let* ((result (if (minusp e)
                              (%negative-integer-power b e)
                              (%integer-power b e)))
                    (status (%fp-inline-exception-status)))
               ;; poll BEFORE signalling anything: an unwind is the one thing
               ;; measured to lose the cumulative flags.
               (%fp-check-inline-exception 'expt (list b e) status)
               result))))
        ((zerop b)
         (if (plusp (realpart e)) (* b e) (report-bad-arg e '(satisfies plusp))))
        ((and (realp b) (plusp b) (realp e)
              ; escape out very small or very large rationals
              ; - avoid problems converting to float
              (typecase b
                (bignum (<= b most-positive-short-float))
                (ratio (cond ((< b 0.5)
                              (>= b least-positive-normalized-short-float))
                             ((> b 3)
                              (<= b most-positive-short-float))))
                (t t)))
         ;; assumes that the library routines are accurate
         ;; (if not, just excise this whole clause)
         (if (or (typep b 'double-float)
                 (typep e 'double-float))
           (with-stack-double-floats ((b1 b)
                                      (e1 e))
             (%double-float-expt! b1 e1 (%make-dfloat)))
           #+32-bit-target
           (target::with-stack-short-floats ((b1 b)
                                             (e1 e))
             (%single-float-expt! b1 e1 (%make-sfloat)))
           #+64-bit-target
           (%single-float-expt (%short-float b) (%short-float e))
           ))
        ((typep b 'rational)
         (let ((r (exp (* e (%rational-log b 1.0d0)))))
           (cond ((typep (realpart e) 'double-float)
                  r)
                 ((typep r 'complex)
                  (complex (%short-float (realpart r)) (%short-float (imagpart r))))
                 (t
                  (%short-float r)))))
        ((typep (realpart b) 'rational)
         (let ((r (exp (* e (%rational-complex-log b 1.0d0)))))
           (if (typep (realpart e) 'double-float)
             r
             (complex (%short-float (realpart r)) (%short-float (imagpart r))))))
        (t
         ;; type upgrade b without losing -0.0 ...
         (let ((r (exp (* e (log-e (* b 1.0d0))))))
           (cond ((or (typep (realpart b) 'double-float)
                      (typep (realpart e) 'double-float))
                  r)
                 ((typep r 'complex)
                  (complex (%short-float (realpart r)) (%short-float (imagpart r))))
                 (t
                  (%short-float r)))))))


        
(defun sqrt (x &aux a b)
  "Return the square root of NUMBER."
  (cond ((zerop x) x)
        ((complexp x)
         (let ((rx (realpart x))
               (ix (imagpart x)))
           (cond ((rationalp rx)
                  (if (zerop rx)
                    (let ((s (sqrt (/ (abs ix) 2))))
                      (complex s (if (minusp ix) (- s) s)))
                    (let* ((s (+ (* rx rx) (* ix ix)))
                           (d (if (ratiop s)
                                (/ (isqrt (%numerator s))
                                   (isqrt (%denominator s)))
                                (isqrt s))))
                      (unless (eql s (* d d))
                        (setf d (%double-float-hypot (%double-float rx)
                                                     (%double-float ix))))
                      (cond ((minusp rx)
                             (setq b (sqrt (/ (- d rx) 2)))
                             (when (minusp ix)
                               (setq b (- b)))
                             (setq a (/ ix (+ b b))))
                            (t
                             (setq a (sqrt (/ (+ rx d) 2)))
                             (setq b (/ ix (+ a a)))))
                      (if (rationalp a)
                        (complex a b)
                        (complex (%short-float a) (%short-float b))))))
                 ((minusp rx)
                  (if (zerop ix)
                    (complex 0 (float-sign ix (sqrt (- rx))))
                    (let ((shift (cond ((< rx -1) -3)
                                       ((and (> rx -5.9604645E-8) (< (abs ix) 5.9604645E-8)) 25)
                                       (t -1))))
                      (setq rx (scale-float rx shift))
                      (let ((s (fsqrt (- (abs (complex rx (scale-float ix shift))) rx))))
                        (setq b (scale-float s (ash (- -1 shift) -1)))
                        (when (minusp ix)
                          (setq b (- b)))
                        (setq a (/ ix (scale-float b 1)))
                        (complex a b)))))
                 (t
                  (if (zerop ix)
                    (complex (sqrt rx) ix)
                    (let ((shift (cond ((> rx 1) -3)
                                       ((and (< rx 5.9604645E-8) (< (abs ix) 5.9604645E-8)) 25)
                                       (t -1))))
                      (setq rx (scale-float rx shift))
                      (let ((s (fsqrt (+ rx (abs (complex rx (scale-float ix shift)))))))
                        (setq a (scale-float s (ash (- -1 shift) -1)))
                        (setq b (/ ix (scale-float a 1)))
                        (complex a b))))))))
        ((minusp x) (complex 0 (sqrt (- x))))
        ((floatp x)
         (fsqrt x))
        ((and (integerp x) (eql x (* (setq a (isqrt x)) a))) a)
        ((and (ratiop x)
              (let ((n (numerator x))
                    d)
                (and (eql n (* (setq a (isqrt n)) a))
                     (eql (setq d (denominator x))
                          (* (setq b (isqrt d)) b)))))
         (/ a b))          
        (t
         (float (fsqrt (float x 0.0d0)) 1.0s0))))



(defun asin (x)
  "Return the arc sine of NUMBER."
  (cond ((and (typep x 'double-float)
              (locally (declare (type double-float x))
                (and (<= -1.0d0 x)
                     (<= x 1.0d0))))
         (%double-float-asin! x (%make-dfloat)))
        ((and (typep x 'single-float)
              (locally (declare (type single-float x))
                (and (<= -1.0s0 x)
                     (<= x 1.0s0))))
         #+32-bit-target
         (%single-float-asin! x (%make-sfloat))
         #+64-bit-target
         (%single-float-asin x))
        ((and (typep x 'rational)
              (<= (abs x) 1))
         (if (integerp x)
           (case x
             (0 0.0s0)                          ; or simply 0 ??
             (1 single-float-half-pi)
             (-1 #.(- single-float-half-pi)))
           (atan x (sqrt (- 1 (* x x))))))
        (t
         (%complex-asin/acos x nil))
        ))


(defun acos (x)
  "Return the arc cosine of NUMBER."
  (cond ((and (typep x 'double-float)
              (locally (declare (type double-float x))
                (and (<= -1.0d0 x)
                     (<= x 1.0d0))))
         (%double-float-acos! x (%make-dfloat)))
        ((and (typep x 'short-float)
              (locally (declare (type short-float x))
                (and (<= -1.0s0 x)
                     (<= x 1.0s0))))
         #+32-bit-target
         (%single-float-acos! x (%make-sfloat))
         #+64-bit-target
         (%single-float-acos x))
        ((and (typep x 'rational)
              (<= (abs x) 1))
         (if (integerp x)
           (case x
             (0 single-float-half-pi)
             (1 0.0s0)                          ; or simply 0 ??
             (-1 single-float-pi))
           (atan (sqrt (- 1 (* x x))) x)))
        (t
         (%complex-asin/acos x t))
        ))

;;; combined complex asin/acos routine
;;; argument acos is true for acos(z); false for asin(z)
;;;
;;; based on Hull, Fairgrieve & Tang, ACM TMS 23, 3, 299-335 (Sept. 1997)
(defun %complex-asin/acos (z acos)
  (let* ((rx (realpart z))
         (ix (imagpart z))
         (x (abs rx))
         (y (abs ix))
         (m (max x y)))
    (if (> m 1.8014399E+16)
      ;; Large argument escape
      (let ((log-s 0)
            ;; True if z is below the real axis.  A positive real
            ;; counts as below, since the branch cut to the right of 1
            ;; is continuous with quadrant IV.
            (below (if (complexp z) (minusp ix) (plusp rx))))
        (if (typep m 'double-float)
          (if (> m #.(/ most-positive-double-float 2))
            (setq log-s double-float-log2)
            (setq z (* 2 z)))
          (if (> m #.(/ most-positive-short-float 2))
            (setq log-s single-float-log2)
            (setq z (* 2 z))))
        (if acos
          (let ((w (+ log-s (log-e z))))
            (if (realp w)
              ;; Avoid the -0.0 real part that (i* w 1) would give.
              (complex (float 0 w) w)
              (i* w (if below +1 -1))))
          (if below
            (i* (+ log-s (log-e (i* z 1))) -1)
            (i* (+ log-s (log-e (i* z -1))) 1))))
      (let ((qrx rx)
            (qx x)
            x-1 y2 s)
        (cond ((rationalp rx)
               (setq x-1 (float (abs (- x 1))))
               (setq rx (float rx))
               (setq x (abs rx))
               (setq y (float y))
               (setq y2 (* y y))
               (setq s (cond ((zerop x-1)
                              y)
                             ((> y x-1)
                              (let ((c (/ x-1 y)))
                                (* y (sqrt (1+ (* c c))))))
                             (t
                              (let ((c (/ y x-1)))
                                (* x-1 (sqrt (1+ (* c c)))))))))
              (t
               (setq x-1 (abs (- x 1)))
               (setq y2 (* y y))
               (setq s (if (zerop x-1)
                         y
                         (sqrt (+ (* x-1 x-1) y2))))))
        (let* ((x+1 (+ x 1))
               (r (sqrt (+ (* x+1 x+1) y2)))
               (a (/ (+ r s) 2))
               (b (/ rx a))
               (ra (if (<= (abs b) 0.6417)
                     (if acos (acos b) (asin b))
                     (let* ((r+x+1 (+ r x+1))
                            (s+x-1 (+ s x-1))
                            (a+x (+ a x))
                            (ry (if (<= qx 1)
                                  (let ((aa (+ (/ y2 r+x+1) s+x-1)))
                                    (sqrt (/ (* a+x aa) 2)))
                                  (let ((aa (+ (/ a+x r+x+1) (/ a+x s+x-1))))
                                    (* y (sqrt (/ aa 2)))))))
                       (if acos (atan ry rx) (atan rx ry)))))
               (ia (if (<= a 1.5)
                     (let* ((r+x+1 (+ r x+1))
                            (s+x-1 (+ s x-1))
                            (ll (if (< qx 1)
                                  (let* ((aa (/ (+ (/ 1 r+x+1) (/ 1 s+x-1)) 2)))
                                    (+ (* aa y2) (* y (sqrt (* aa (1+ a))))))
                                  (let* ((a-1 (/ (+ (/ y2 r+x+1) s+x-1) 2)))
                                    (+ a-1 (sqrt (* a-1 (1+ a))))))))
                       (log1+ ll))
                     (log (+ a (sqrt (1- (* a a))))))))
          ;; final fixup of signs
          (if acos
            (if (complexp z)
              (if (typep ix 'float)
                (setq ia (float-sign (- ix) ia))
                (if (plusp ix)
                  (setq ia (- ia))))
              (if (< qrx -1)
                (setq ia (- ia))))
            (if (complexp z)
              (if (typep ix 'float)
                (setq ia (float-sign ix ia))
                (if (minusp ix)
                  (setq ia (- ia))))
              (if (> qrx 1)
                (setq ia (- ia)))))
          (complex ra ia))))))


(defun fsqrt (x)
  (etypecase x
    (double-float (%double-float-sqrt! x (%make-dfloat)))
    (single-float
     #+32-bit-target
     (%single-float-sqrt! x (%make-sfloat))
     #+64-bit-target
     (%single-float-sqrt x))))



(defun %df-atan2 (y x)
  (if (zerop x)
    (if (zerop y)
      (if (plusp (float-sign x))
        (if (eql y -0.0d0)
          -0.0d0
          0.0d0)
        (float-sign y pi))
      (float-sign y double-float-half-pi))
    (%double-float-atan2! y x (%make-dfloat))))

#+32-bit-target
(defun %sf-atan2! (y x)
  (if (zerop x)
    (if (zerop y)
      (if (plusp (float-sign x))
        ;; Don't return Y (which may be stack-consed) here.
        ;; We know that (ZEROP Y) is true, so:
        (if (eql y -0.0s0)
          -0.0s0
          0.0s0)
        (float-sign y single-float-pi))
      (float-sign y single-float-half-pi))
    (%single-float-atan2! y x (%make-sfloat))))

#+64-bit-target
(defun %sf-atan2 (y x)
  (if (zerop x)
    (if (zerop y)
      (if (plusp (float-sign x))
        y
        (float-sign y single-float-pi))
      (float-sign y single-float-half-pi))
    (%single-float-atan2 y x)))

#+(and 64-bit-target (not (or arm64-target x8664-target)))
(defun %short-float-exp (n)
  (let* ((bits (single-float-bits n)))
    (declare (type (unsigned-byte 32) bits))
    (ldb (byte IEEE-single-float-exponent-width IEEE-single-float-exponent-offset) bits)))


#+64-bit-target
(defun set-%short-float-exp (float exp)
  (host-single-float-from-unsigned-byte-32
   (dpb exp
        (byte IEEE-single-float-exponent-width
              IEEE-single-float-exponent-offset)
        (the (unsigned-byte 32) (single-float-bits float)))))

#+64-bit-target
(defun %%scale-sfloat (float int)
  (* (the single-float float)
     (the single-float (host-single-float-from-unsigned-byte-32
                        (dpb int
                             (byte IEEE-single-float-exponent-width
                                   IEEE-single-float-exponent-offset)
                             0)))))

#+(and 64-bit-target (not (or arm64-target x8664-target)))
(defun %double-float-exp (n)
  (let* ((highword (double-float-bits n)))
    (declare (fixnum highword))
    (logand (1- (ash 1 IEEE-double-float-exponent-width))
            (ash highword (- (- IEEE-double-float-exponent-offset 32))))))

#+64-bit-target
(defun set-%double-float-exp (float exp)
  (let* ((highword (double-float-bits float)))
    (declare (fixnum highword))
    (setf (uvref float target::double-float.val-high-cell)
          (dpb exp
               (byte IEEE-double-float-exponent-width
                     (- IEEE-double-float-exponent-offset 32))
               highword))
    exp))

#+64-bit-target
(defun %integer-decode-double-float (f)
  (multiple-value-bind (hiword loword) (double-float-bits f)
    (declare (type (unsigned-byte 32) hiword loword))
    (let* ((exp (ldb (byte IEEE-double-float-exponent-width
                           (- IEEE-double-float-exponent-offset 32))
                     hiword))
           (mantissa (logior
                      (the fixnum
                        (dpb (ldb (byte (- IEEE-double-float-mantissa-width 32)
                                        IEEE-double-float-mantissa-offset)
                                  hiword)
                             (byte (- IEEE-double-float-mantissa-width 32)
                                   32)
                             loword))
                      (if (zerop exp)
                        0
                        (ash 1 IEEE-double-float-hidden-bit))))
           (sign (if (logbitp 31 hiword) -1 1)))
      (declare (fixnum exp mantissa sign))
      (values (ldb (byte 25 28) mantissa)
              (ldb (byte 28 0) mantissa)
              exp
              sign))))

;;; end of l0-float.lisp
