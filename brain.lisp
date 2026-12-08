;;; MARK — chat interface (the brain lives in core.lisp)
;;; Run: ./run.sh
;;; Dialogue view: user: ... / mark: ...

(require :asdf)
(load (merge-pathnames "core.lisp" *load-pathname*))

(load-memory)
(load-macros)
(load-codes)
(load-personas)
(load-agent-state)
(load (merge-pathnames "eliza2.lisp" *load-pathname*))

;; глаза: чтение страниц через lynx. модуль необязательный — если его нет или он битый,
;; чат должен продолжать работать, поэтому ошибка только печатается.
(handler-case (load (merge-pathnames "plugins/lynx.lisp" *load-pathname*))
  (error (e) (format *error-output* "lynx module skipped: ~a~%" e)))

(say :banner *version*)

(loop for line = (read-line *standard-input* nil nil) while line do
  (let ((l (string-trim '(#\Newline #\Space) line)))
    (when (string-equal l "exit") (return))
    (unless (string= l "")
      (format t "~a: ~a~%" "user" l)
      (format t "mark: ")
      (process-message l))))
