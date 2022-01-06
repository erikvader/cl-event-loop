(ql:quickload "loopy")
(defpackage :loopy-testing
  (:use :cl :loopy)
  (:shadowing-import-from :log :log))
(in-package :loopy-testing)

(defun hello-world ()
  (log "hejsan svejsan!")
  'cmd/none)

(defun chain ()
  (log "goddag")
  (values 'cmd/none #'hello-world))

(defun spammer ()
  (log "a~%")
  (values '(cmd/sleep 1) :myself))

(defun spammer2 ()
  (log "b~%")
  (values '(cmd/sleep 2) :myself))

(defun faulty ()
  (log "hej"))

(defun input ()
  (log "reading input...")
  (values 'cmd/stdin (lambda (line)
                       (log "i read: " line)
                       'cmd/none)))

(defun forker ()
  (log "I am a fork")
  (values 'cmd/none (list #'chain #'hello-world #'quitter)))

(defun quitter ()
  (values '(cmd/sleep 10) (lambda () 'cmd/exit)))

(start #'forker)
