(defpackage :loopy
  (:use :cl :non-block-io :arrows :iterate :queues :alexandria)
  (:import-from :osicat :get-monotonic-time)
  (:shadowing-import-from :log :log))
(in-package :loopy)

(defun car< (cs1 cs2)
  (< (car cs1) (car cs2)))

(defun start (initial-thunks)
  (let ((thunks (let ((x (make-queue :simple-queue)))
                  (iter (for i in initial-thunks)
                        (qpush x i))
                  x))
        (sleepers (make-queue :priority-queue :comparison #'car<))
        (stdin (make-buffered-stream *standard-input*))
        stdin-thunk)
    (block main
      (loop (when (and (not (qtop thunks))
                       (not (qtop sleepers))
                       (not stdin-thunk))
              (log "There is nothing left to do")
              (return-from main))
            ;; eval thunks
            (iter (with n = (qsize thunks))
                  (for i below n)
                  (for thunk next (qpop thunks))
                  (multiple-value-bind (cmd next-thunk) (funcall thunk)
                    (let ((next-thunk (cond
                                        ((null next-thunk))
                                        ((functionp next-thunk)
                                         next-thunk)
                                        ((eq t next-thunk)
                                         thunk)
                                        (t
                                         (error "received invalid next-thunk: ~s"
                                                next-thunk)))))
                      (cond
                        ((eq cmd :stdin)
                         (when stdin-thunk
                           (error "can't have two thunks waiting on stdin at the same time"))
                         (setq stdin-thunk next-thunk))
                        ((and (consp cmd)
                              (eq (car cmd) :sleep))
                         (some->> next-thunk
                                  (cons (+ (get-monotonic-time)
                                           (cdr cmd)))
                                  (qpush sleepers)))
                        ((or (null cmd)
                             (eq cmd :none))
                         (some->> next-thunk (qpush thunks)))
                        ((eq cmd :exit)
                         (log "received the cmd :exit")
                         (return-from main))
                        (t
                         (error "received unknown cmd: ~s" cmd))))))
            ;; check sleepers
            (let ((now (get-monotonic-time)))
              (iter (for top next (qtop sleepers))
                    (while (and top
                                (< (car top) now)))
                    ;;TODO: put it in front as it should run asap
                    (qpush thunks (cdr (qpop sleepers)))))
            ;; check io
            (when stdin-thunk
              (if (eof-p stdin)
                  (progn (qpush thunks (lambda () (funcall stdin-thunk nil)))
                         (setq stdin-thunk nil))
                  (when-let (line (read-line-non-block stdin))
                    (qpush thunks (let ((stdin-thunk stdin-thunk))
                                    (lambda () (funcall stdin-thunk line))))
                    (setq stdin-thunk nil))))
            ;; maybe sleep, maybe block
            ;TODO: buf-io-poll med timeout
            (cond
              ((qtop thunks))
              ())
            (sleep 1)))
    (log "exited")))
