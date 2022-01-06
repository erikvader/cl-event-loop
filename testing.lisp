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

(defun move-in-move-out ()
  (values 'cmd/none (list (lambda ()
                            (values 'cmd/move-in (lambda (addr)
                                                   (log "I moved in!" addr)
                                                   (list 'cmd/move-out addr)))))))

(defun receiver ()
  (values 'cmd/move-in
          (lambda (addr1)
            (values 'cmd/move-in
                    (lambda (addr2)
                      (values 'cmd/none
                              (list (lambda () (sender addr1 addr2))
                                    (lambda ()
                                      (values (list 'cmd/recv addr2)
                                              (lambda (msg from)
                                                (log msg from)
                                                'cmd/none))))))))))

(defun sender (from to)
  (list 'cmd/send to "hejsan" from))

(start #'receiver)
