(defpackage :loopy
  (:use :cl :non-block-io :arrows :iterate :queues :alexandria)
  (:import-from :osicat :get-monotonic-time)
  (:shadowing-import-from :log :log)
  (:export :start))
(in-package :loopy)
(require :queues.simple-queue)
(require :queues.priority-queue)

(defun car< (cs1 cs2)
  (< (car cs1) (car cs2)))

(defun start (initial-thunks)
  (let ((thunks (let ((x (make-queue :simple-queue)))
                  (iter (for i in initial-thunks)
                        (qpush x i))
                  x))
        (sleepers (make-queue :priority-queue :compare #'car<))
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
                  (multiple-value-bind (cmd next-thunks) (funcall thunk)
                    (let ((next-thunks (iter (with ts = (if (listp next-thunks)
                                                            next-thunks
                                                            (list next-thunks)))
                                             (for f in ts)
                                             (collect (cond
                                                        ((functionp f) f)
                                                        ((or (eq t f)
                                                             (eq :myself f))
                                                         thunk)
                                                        (t
                                                         (error "received invalid thunks: ~s"
                                                                next-thunks)))))))
                      (cond
                        ((eq cmd :stdin)
                         (assert (not stdin-thunk) nil "a thunk is already waiting for stdin")
                         (assert (= 1 (length next-thunks)) nil
                                 "can't have two thunks waiting on stdin at the same time")
                         (setq stdin-thunk (first next-thunks)))
                        ((and (consp cmd)
                              (eq (car cmd) :sleep))
                         (assert next-thunks nil "there are no thunks to schedule")
                         (dolist (nt next-thunks)
                           (->> nt
                                (cons (+ (get-monotonic-time)
                                         (cdr cmd)))
                                (qpush sleepers))))
                        ((eq cmd :none)
                         (dolist (nt next-thunks)
                           (qpush thunks nt)))
                        ((eq cmd :exit)
                         (log "received the cmd :exit")
                         (when next-thunks
                           (log "but weirdly with a non-nil thunk: " next-thunks))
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
                  (progn (qpush thunks (let ((stdin-thunk stdin-thunk))
                                         (lambda () (funcall stdin-thunk nil))))
                         (setq stdin-thunk nil))
                  (when-let (line (read-line-non-block stdin))
                    (qpush thunks (let ((stdin-thunk stdin-thunk))
                                    (lambda () (funcall stdin-thunk line))))
                    (setq stdin-thunk nil))))
            ;; maybe sleep, maybe block
            (let ((thunks-p (qtop thunks))
                  (sleepers-p (qtop sleepers))
                  (stdin-p (and stdin-thunk (not (eof-p stdin)))))
              (cond
                (thunks-p nil)
                ((and sleepers-p stdin-p)
                 (listen-timeout stdin (max 0 (- (car (qtop sleepers))
                                                 (get-monotonic-time)))))
                ((and (not sleepers-p) stdin-p)
                 (listen-block stdin))
                ((and sleepers-p (not stdin-p))
                 (sleep (max 0 (- (car (qtop sleepers))
                                  (get-monotonic-time)))))
                ;; otherwise, there is nothing to do
                ))))
    (log "exited")))
