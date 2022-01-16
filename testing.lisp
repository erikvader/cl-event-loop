(ql:quickload "loopy")
(defpackage :loopy-testing
  (:use :cl :loopy)
  (:import-from :alexandria :rotate)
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

(defun singaller ()
  (log "hej")
  (thunk-return 'cmd/none)
  (log "im not written!"))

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
                                      (let ((tail (lambda ()
                                                    (log "the end")
                                                    'cmd/none))
                                            body)
                                        (macrolet ((recurse ()
                                                     '(thunk-return 'cmd/none body))
                                                   (skip ()
                                                     '(thunk-return 'cmd/none tail)))
                                          (setq body (lambda ()
                                                       (log "body")
                                                       (values (list 'cmd/recv addr2)
                                                               (lambda (msg from)
                                                                 (log msg from)
                                                                 (when (string= msg "hejsan")
                                                                   (recurse))
                                                                 (skip)))))
                                          (recurse)))))))))))

(defun sender (from to)
  (values
   (list 'cmd/send to "hejsan" from)
   (lambda ()
     (list 'cmd/send to "hejsan2" from))))

(defactor stdin-actor
    ()
  (await (stdin line))
  (format t "i read ~a" line))

(defactor spawner
    ((x nil))
  (await (if x
             ((format t "yay~%"))
             ((format t "nay1~%")
              (await (wait 1))
              (format t "nay2~%"))))
  (format t "hej"))

(defactor looper
    ((i 0))
  (await (loop (when (> i 5)
                 (skip))
               (incf i)
               (format t "hej")
               (await (wait 1)))))

; grep ;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
(defparameter *workers* 4)

(defactor grep
    ((worker-i 0)
     worker-aids)
  (await (spawn #'grep-collector collector-aid))
  (await (loop (when (>= worker-i *workers*)
                 (skip))
               (await (spawn #'grep-worker worker-aid))
               (await (send collector-aid worker-aid))
               (push worker-aid worker-aids)
               (incf worker-i)))
  (format t "the pids are: ~s and ~s" worker-aids collector-aid)
  (await (loop (await (stdin line))
               (when (not line)
                 (skip))
               (await (send line (car worker-aids)))
               (setq worker-aids (rotate worker-aids))))
  (setq worker-i 0)
  (await (loop (when (>= worker-i *workers*)
                 (skip))
               (await (send nil (pop worker-aids)))
               (incf worker-i)))
  (format t "grep is done~%"))

(defactor grep-worker
    ()
  (await (recv collector-aid))
  (await (loop (await (recv line))
               (await (if line
                          ()
                          ((await (send nil collector-aid))
                           (skip))))
               ;; process line
               (await (send line collector-aid))))
  (format t "worker done~%"))

(defactor grep-collector
    ((dead-workers 0))
  (await (loop (await (recv line))
               (unless line
                 (incf dead-workers))
               (when (>= dead-workers *workers*)
                 (skip))
               (princ line)))
  (format t "collector done~%"))

(start #'grep)
; end of grep ;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
