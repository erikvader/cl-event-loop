(defpackage :loopy
  (:use :cl :non-block-io :arrows :iterate :queues :alexandria :data-list)
  (:import-from :osicat :get-monotonic-time)
  (:shadowing-import-from :log :log)
  (:export
   ;; loop
   :start
   :cmd/stdin
   :cmd/sleep
   :cmd/none
   :cmd/exit
   :cmd/move-in
   :cmd/move-out
   :cmd/send
   :cmd/recv
   :thunk-return
   ;; actor
   :defactor
   :await
   :wait
   :recv
   :send
   :stdin
   :spawn
   :recurse
   :skip))
(in-package :loopy)
(require :queues.simple-queue)
(require :queues.priority-queue)

(defun car< (cs1 cs2)
  (< (car cs1) (car cs2)))

(define-condition thunk-return ()
  ((cmd :initarg :cmd)
   (next-thunks :initarg :next-thunks
                :initform nil)))

(defmacro thunk-return (cmd &optional next-thunks)
  `(signal 'thunk-return :cmd ,cmd :next-thunks ,next-thunks))

(defclass state ()
  ((thunks
    :documentation "the queue of thunks to execute next"
    :accessor thunks
    :initform (make-queue :simple-queue))
   (sleepers
    :documentation "prio-queue of thunks waiting to execute after a scheduled time"
    :accessor sleepers
    :initform (make-queue :priority-queue :compare #'car<))
   (stdin
    :documentation "a buffered stream that supports non-blocking operations"
    :accessor stdin
    :initform (make-buffered-stream *standard-input*))
   (stdin-thunk
    :documentation "the thunk currectly waiting for input from stdin"
    :accessor stdin-thunk
    :initform nil)
   (exit
    :documentation "non-nil if the loop should stop"
    :accessor exit
    :initform nil
    :type boolean)
   (inboxes
    :documentation "mapping addresses to queues, i.e., inboxes."
    :accessor inboxes
    :initform (make-hash-table)
    :type hash-table)
   (waiting
    :documentation "mapping addresses to thunks that are waiting for a message"
    :accessor waiting
    :initform (make-hash-table)
    :type hash-table)
   (next-address
    :documentation "the next available address"
    :accessor next-address
    :initform 0
    :type fixnum)))

(defun nothing-to-do-p (state)
  (with-slots (thunks sleepers stdin-thunk) state
    (and (not (qtop thunks))
         (not (qtop sleepers))
         (not stdin-thunk))))

(defun cmd/move-in (state next-thunks)
  (with-slots (thunks next-address inboxes) state
    (log "moved in" (length next-thunks) "thunks with address" next-address)
    (iter (for nt in next-thunks)
          (qpush thunks (let ((nt nt)
                              (n next-address))
                          (lambda () (funcall nt n)))))
    (setf (gethash next-address inboxes)
          (make-queue :simple-queue))
    (incf next-address)))

(defun cmd/move-out (state next-thunks address)
  (cmd/none state next-thunks)
  (with-slots (inboxes waiting) state
    (assert (gethash address inboxes nil) () "already moved out ~a" address)
    (log "moved out" address ","
         "there were" (qsize (gethash address inboxes)) "messages that got thrown away")
    (remhash address inboxes)
    (when (remhash address waiting)
      (log "threw away a thunk that was waiting for a message on" address))))

(defun moved-in-p (state address)
  (gethash address (inboxes state) nil))

(defun cmd/recv (state next-thunks my-address)
  (assert (moved-in-p state my-address))
  (assert (= 1 (length next-thunks)) () "can only give the message to one thunk") ;;TODO: eller?
  (with-slots (waiting inboxes thunks) state
    (assert (not (gethash my-address waiting nil)) () "there already is a thunk waiting on this address")
    (if-let (m (qpop (gethash my-address inboxes) nil))
      (destructuring-bind (msg . sender) m
          (log "queueing a thunk with address" my-address "which received a message from" sender)
          (qpush thunks (lambda ()
                          (funcall (car next-thunks) msg sender))))
      (progn
        (log "there are no messages for" my-address ", going into waiting")
        (setf (gethash my-address waiting)
              (car next-thunks))))))

(defun cmd/send (state next-thunks to-address msg from-address)
  (assert (moved-in-p state to-address))
  (assert (moved-in-p state from-address))
  (cmd/none state next-thunks)
  (log "sent" msg "to" to-address "from" from-address)
  (with-slots (thunks waiting inboxes) state
    (qpush (gethash to-address inboxes)
           (cons msg from-address))
    (when-let (w (gethash to-address waiting nil))
      (remhash to-address waiting)
      (cmd/recv state (list w) to-address))))

(defun cmd/exit (state next-thunks)
  (log "received the cmd :exit")
  (when next-thunks
    (log "but weirdly with a non-nil thunk: " next-thunks))
  (setf (exit state) t))

(defun cmd/stdin (state next-thunks)
  (with-slots (stdin-thunk) state
    (assert (not stdin-thunk) nil "a thunk is already waiting for stdin")
    (assert (= 1 (length next-thunks)) nil
            "can't have two thunks waiting on stdin at the same time")
    (setf stdin-thunk (first next-thunks))))

(defun cmd/sleep (state next-thunks delay)
  (assert next-thunks nil "there are no thunks to schedule")
  (dolist (nt next-thunks)
    (->> nt
         (cons (+ (get-monotonic-time)
                  delay))
         (qpush (sleepers state)))))

(defun cmd/none (state next-thunks)
  (dolist (nt next-thunks)
    (qpush (thunks state) nt)))

(defun eval-thunks (state)
  (with-slots (thunks) state
    (iter (with n = (qsize thunks))
          (for i below n)
          (for thunk next (qpop thunks))
          (multiple-value-bind (cmd next-thunks) (handler-case (funcall thunk)
                                                   (thunk-return (tr)
                                                     (with-slots (cmd next-thunks) tr
                                                       (values cmd next-thunks))))
            (assert cmd () "a thunk must atleast return a cmd")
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
                                                        next-thunks))))))
                  (cmd-fun (if (listp cmd) (car cmd) cmd))
                  (cmd-args (when (listp cmd) (cdr cmd))))
              ;;TODO: whitelist?
              (apply cmd-fun state next-thunks cmd-args)))
          (when (exit state)
            (return)))))

(defun enqueue-sleepers (state)
  (with-slots (sleepers thunks) state
    (let ((now (get-monotonic-time)))
      (iter (for top next (qtop sleepers))
            (while (and top
                        (< (car top) now)))
            ;;TODO: put it in front as it should run asap
            (qpush thunks (cdr (qpop sleepers)))))))

(defun process-io (state)
  (with-slots (stdin-thunk stdin thunks) state
    (when stdin-thunk
      (if (eof-p stdin)
          (progn (qpush thunks (let ((stdin-thunk stdin-thunk))
                                 (lambda () (funcall stdin-thunk nil))))
                 (setq stdin-thunk nil))
          (when-let (line (read-line-non-block stdin))
            (qpush thunks (let ((stdin-thunk stdin-thunk))
                            (lambda () (funcall stdin-thunk line))))
            (setq stdin-thunk nil))))))

(defun maybe-sleep (state)
  (with-slots (thunks sleepers stdin-thunk stdin) state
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

(defun start-thunk (initial-thunk)
  (let ((state (make-instance 'state)))
    (qpush (thunks state) initial-thunk)
    (loop (when (nothing-to-do-p state)
            (log "There is nothing left to do")
            (return))
          (eval-thunks state)
          ;;NOTE: if a thunk wants to exit
          (when (exit state)
            (return))
          (enqueue-sleepers state)
          (process-io state)
          (maybe-sleep state))
    (log "exited")))

(defun start (initial-actor)
  (start-thunk (lambda ()
                 (values 'cmd/move-in
                         initial-actor))))
