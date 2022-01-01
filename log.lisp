(defpackage :log
  (:use :cl)
  (:shadow cl:log))
(in-package :log)

(defun log (&rest to-log)
  (multiple-value-bind (seconds minute hour day month year) (get-decoded-time)
    (funcall #'format t "[~a-~a-~a ~a:~a.~a] ~{~a~^, ~}~%" year month day hour minute seconds to-log)))
