(in-package :loopy)

;;TODO: are all needed?
(eval-when (:compile-toplevel :load-toplevel :execute)
  (defvar *plug-hole* (gensym "hole"))
  (defvar *my-address* 'my-address)
  (defparameter *plugs* '((move-in . plug-move-in)
                          (move-out . plug-move-out)
                          (stdin . plug-stdin)
                          (wait . plug-wait)
                          (recv . plug-recv)
                          (send . plug-send)
                          (spawn . plug-spawn)
                          (if . plug-if)))


  (defun plug-wait (duration)
    `(lambda (,*plug-hole*)
       `(values '(cmd/sleep ,',duration)
                (lambda () ,,*plug-hole*))))

  (defun plug-stdin (var)
    `(lambda (,*plug-hole*)
       `(values 'cmd/stdin
                (lambda (,',var)
                  ,,*plug-hole*))))

  (defun plug-body (body)
    `(lambda (,*plug-hole*)
       `(progn ,@',body
               ,,*plug-hole*)))

  (defun plug-recv (msg from)
    `(lambda (,*plug-hole*)
       `(values `(cmd/recv ,,',*my-address*)
                (lambda (,',msg ,',from)
                  ,,*plug-hole*))))

  (defun plug-send (msg to)
    `(lambda (,*plug-hole*)
       `(values `(cmd/send ,,',to ,,',msg ,,',*my-address*)
                (lambda ()
                  ,,*plug-hole*))))

  (defun plug-move-in ()
    `(lambda (,*plug-hole*)
       `(values 'cmd/move-in
                (lambda (,',*my-address*)
                  ,,*plug-hole*))))

  (defun plug-move-out ()
    `(lambda (,*plug-hole*)
       `(values `(cmd/move-out ,,',*my-address*)
                (lambda ()
                  ,,*plug-hole*))))

  (defun plug-spawn (child child-address)
    `(lambda (,*plug-hole*)
       `(values 'cmd/move-in
                (list ,',child (lambda (,',child-address)
                                 ,,*plug-hole*)))))

  (defun plug-if (condition then-case else-case)
    (let ((continue (gensym "continue"))
          (then (gensym "then"))
          (else (gensym "else")))
      `(lambda (,*plug-hole*)
         `(let* ((,',continue (lambda () ,,*plug-hole*))
                 (,',then (lambda () ,(de-await ',then-case '(values 'cmd/none ,continue))))
                 (,',else (lambda () ,(de-await ',else-case '(values 'cmd/none ,continue)))))
            (values 'cmd/none
                    (if ,',condition ,',then ,',else))))))

  ;; (funcall (eval (plug-if '(and nil t) '((+ 1 1)) '((+ 2 2))))
  ;;          '(+ 42 69))
  ;; (funcall (eval (plug-move-in))
  ;;          '(+ 42 69))
  ;; (plug-wait 4)(LAMBDA (#:|hole0|) (LIST 'VALUES ''(CMD/SLEEP 4) `(LAMBDA () ,#:|hole0|)))
  ;; (funcall (eval (plug-wait 4))
  ;;          '(+ 42 69))
  ;; (funcall (eval (plug-body '((+ 1 2) (/ 5 7))))
  ;;          '(+ 42 69))

  (defun awaitp (form)
    "form == (await ...)?"
    (and (listp form)
         (eq (car form) 'await)))

  (defun split-awaits (body)
    "splits body into components"
    (iter (for group in (groupby #'awaitp body))
          (if (awaitp (car group))
              (nconcing group)
              (collect group))))

  (defun plugify (components)
    "converts a list of components into plugs"
    (iter (for c in components)
          (collect (eval (if (awaitp c)
                             (apply (cdr (assoc (caadr c) *plugs*))
                                    (cdadr c))
                             (plug-body c))))))

  (defun combine-plugs (plugs end)
    "plugs a list of plugs into each other, ending with a cmd/none"
    (reduce (lambda (p x) (funcall p x)) plugs :from-end t :initial-value end))

  (defun de-await (body &optional (end ''cmd/none))
    "Converts a list of statements (possibly with awaits) into nested thunks. The
innermost thunk returns END."
    (-> (split-awaits body)
        (plugify)
        (combine-plugs end))))

(defmacro defactor (name local-variables &body body)
  `(defun ,name (,*my-address*)
     (let ,local-variables
       ,(de-await body `(list 'cmd/move-out ,*my-address*)))))

;; (defactor example-simple
;;     ()
;;   (setq my-address 5)
;;   (await (recv msg from)))

;; (defactor stdin-actor
;;     ()
;;   (await (stdin line))
;;   (format t "i read ~a" line))

;; (defactor example
;;     ((asd 2)
;;      (omg "hej")
;;      msg
;;      from)
;;   (+ 1 2)
;;   (await (recv msg from))
;;   (await (wait 3))
;;   (log "hejsan" msg from)
;;   (await (recursive
;;           (+ 1 1)
;;           (stdin msg)
;;           (when (string= msg "hej")
;;             (skip))
;;           (recurse)))
;;   (log "slutet")
;;   (await (spawn example)))
