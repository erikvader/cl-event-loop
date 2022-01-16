(defpackage :data-list
  (:use :cl :iterate)
  (:import-from :alexandria :circular-list)
  (:export :span :groupby :drop-while))
(in-package :data-list)

(defun drop-while (pred xs)
  "from haskell's Data.List"
  (if (and xs (funcall pred (car xs)))
      (drop-while pred (cdr xs))
      xs))

(defun span (pred xs)
  "from haskell's Data.List"
  (iter (with rest = xs)
        (for x in xs)
        (if (funcall pred x)
            (progn
              (collect x into retrun)
              (setq rest (cdr rest)))
            (finish))
        (finally (return (values retrun rest)))))

(defun groupby (pred xs)
  "almost the same as in haskell's Data.List"
  (iter (while xs)
        (for p in (circular-list pred (complement pred)))
        (multiple-value-bind (retrun rest) (span p xs)
          (collect retrun into groups)
          (setq xs rest))
        (finally (return (drop-while #'null groups)))))
