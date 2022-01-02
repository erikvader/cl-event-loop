(ql:quickload "loopy")
(defpackage :loopy-testing
  (:use :cl :loopy)
  (:shadowing-import-from :log :log))
(in-package :loopy-testing)

(defun hello-world ()
  (log "hejsan svejsan!")
  :none)

(defun chain ()
  (log "goddag")
  (values :none #'hello-world))

(defun spammer ()
  (log "a~%")
  (values '(:sleep . 1) :myself))

(defun faulty ()
  (log "hej"))

(defun input ()
  (log "reading input...")
  (values :stdin (lambda (line)
                   (log "i read: " line)
                   :none)))

(start (list #'input))
