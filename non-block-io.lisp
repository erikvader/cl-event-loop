(defpackage :non-block-io
  (:use :cl)
  (:shadow cl:read-line)
  (:export
   :make-buffered-stream
   :read-line-non-block
   :read-line-block
   :read-line-timeout
   :eof-p
   :listen-block
   :listen-timeout))
(in-package :non-block-io)

(defclass buffered-stream ()
  ((partial-line
    :initform (make-array 10 :element-type 'character :fill-pointer 0 :adjustable t))
   (stream
    :initarg :stream)
   (eof
    :initform nil)))

(defun make-buffered-stream (stream)
  "Create a line-buffered stream object."
  (make-instance 'buffered-stream :stream stream))

(defun read-line-impl (bs read-fun)
  (with-slots (partial-line stream eof) bs
    (let ((mc (funcall read-fun stream nil t)))
      (when (eq mc t)
        (setf eof t))
      (cond ((or (eql mc #\Newline)
                 (and (eq mc t)
                      (> (fill-pointer partial-line) 0)))
             (prog1 (copy-seq partial-line)
               (setf (fill-pointer partial-line) 0)))
            ((characterp mc)
             (vector-push-extend mc partial-line)
             (read-line-impl bs read-fun))))))

(defun read-line-non-block (bs)
  "Tries to read as many characters as possible, either until a newline or if there are no
more characters to read."
  (read-line-impl bs #'read-char-no-hang))

(defun read-line-block (bs)
  "Blocks until a whole line has been read."
  (read-line-impl bs #'read-char))

(defun read-line-timeout (bs timeout-sec)
  "Blocks and reads a whole line with a timeout."
  (handler-case (sb-sys:with-deadline (:seconds (float timeout-sec))
                  (read-line-block bs))
    (sb-sys:deadline-timeout () nil)))

(defun eof-p (bs)
  "non-nil if eof has been reached, i.e. there will never be any new lines."
  (slot-value bs 'eof))

(defun listen-block (bs)
  "Blocks until a character is available"
  (let ((c (peek-char nil (slot-value bs 'stream) nil t)))
    (if (eq c t)
        (progn
          (setf (slot-value bs 'eof) t)
          nil)
        c)))

(defun listen-timeout (bs timeout-sec)
  "Block until either a character is available or until timeout. Returns non-nil if a
character is available and nil otherwise."
  (handler-case (sb-sys:with-deadline (:seconds (float timeout-sec))
                  (listen-block bs))
    (sb-sys:deadline-timeout () nil)))

;; NOTE: test code
;; (let ((sb (make-buffered-stream *standard-input*)))
  ;; (listen-timeout sb 5)
  ;; (print (eof-p sb))
  ;; (loop
  ;;  (format t "waiting...")
  ;;  (listen-timeout sb 5)
  ;;   (when (eof-p sb) (return))
  ;;  (format t "res1:~s~%" (read-line-non-block sb)))
  ;; (princ "timeout!!")
  ;; (terpri)
  ;; (format t "res2:~s~%" (read-line-timeout sb 5))
  ;; )
