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

(defun spammer2 ()
  (log "b~%")
  (values '(:sleep . 2) :myself))

(defun faulty ()
  (log "hej"))

(defun input ()
  (log "reading input...")
  (values :stdin (lambda (line)
                   (log "i read: " line)
                   :none)))

(defun forker ()
  (log "I am a fork")
  (values :none (list #'chain #'hello-world)))

(defun quitter ()
  (values '(:sleep . 10) (lambda () :exit)))

;TODO: input försvinner om jag väntar för länge
(start (list #'spammer #'spammer2 #'input))
