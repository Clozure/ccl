;;;; Smoke: NSOffState / NSControlStateValue* are constants, not dyld vars.
;;;;
;;;;   ./darm64cl --no-init --batch < tools/darwin-nsoffstate-smoke.lisp
(in-package :ccl)

(setq *warn-if-redefine-kernel* nil)
(load (merge-pathnames "library/parse-ffi.lisp" (ccl-directory))
      :verbose nil)

;; parse-ffi leaves static-storage vars out of vars.cdb (ffi-form-static-p).
(assert (ffi-form-static-p
         '(:var ("" 0) "NSOffState" (:typedef "NSControlStateValue") (:static)))
        () "(:static) not detected")
(assert (not (ffi-form-static-p
              '(:var ("" 0) "NSControlTintDidChangeNotification"
                (:typedef "NSNotificationName") (:extern))))
        () "(:extern) treated as static")

(use-interface-dir :cocoa)
(assert (eql #$NSOffState 0))
(assert (eql #$NSOnState 1))
(assert (eql #$NSMixedState -1))
(assert (eql #$NSControlStateValueOff 0))
(assert (eql #$NSControlStateValueOn 1))
(assert (eql #$NSControlStateValueMixed -1))
(format t "~&#$NSOffState=~s #$NSControlStateValueOff=~s #$NSMixedState=~s~%"
        #$NSOffState #$NSControlStateValueOff #$NSMixedState)

(format t "~&DARWIN-NSOFFSTATE-SMOKE-OK~%")
(quit 0)
