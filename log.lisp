(defpackage :log
  (:use :cl)
  (:shadow cl:log)
  (:export :log))
(in-package :log)

(defun log (&rest to-log)
  (multiple-value-bind (seconds minute hour day month year) (get-decoded-time)
    ;TODO: zero-pad all numbers
    ;TODO: check if first argument is a format string, and format according to that
    (funcall #'format t
             "~&[~d-~2,'0d-~2,'0d ~2,'0d:~2,'0d:~2,'0d] ~{~a~^ ~}~%"
             year month day hour minute seconds to-log)))
