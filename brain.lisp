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

(say :banner *version*)

(loop for line = (read-line *standard-input* nil nil) while line do
  (let ((l (string-trim '(#\Newline #\Space) line)))
    (when (string-equal l "exit") (return))
    (unless (string= l "")
      (format t "~a: ~a~%" "user" l)
      (format t "mark: ")
      (process-message l))))
