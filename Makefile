loopy: loopy.lisp
	sbcl --eval '(asdf:load-asd (truename "loopy.asd"))' \
--eval '(ql:quickload "loopy")' \
--eval '(sb-ext:save-lisp-and-die "loopy")'

.PHONY: shell
shell:
	rlwrap sbcl --eval '(asdf:load-asd (truename "loopy.asd"))' \
--eval '(ql:quickload "loopy")'
