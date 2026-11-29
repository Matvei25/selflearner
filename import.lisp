;;; MARK: import a dataset into memory and the corpus
;;; Run: sbcl --script import.lisp <files...>
;;;   *.lisp — pairs (sft_lisp.lisp format) -> memory (confidence 1.0)
;;;   *.txt  — lines (corpus.txt format) -> markov corpus
;;; Pairs with the same question overwrite the old ones (the dataset beats guesses)

(require :asdf)
(load (merge-pathnames "core.lisp" *load-pathname*))

(load-memory)

(defun import-pairs (path)
  "add pairs from an s-expr file ((question answer) ...) into memory"
  (let ((added 0) (replaced 0))
    (handler-case
        (with-open-file (in path)
          (let ((data (read in)))
            (dolist (pair data)
              (when (and (listp pair) (>= (length pair) 2))
                (let ((norm (normalize (first pair))))
                  (if (find-if (lambda (e) (string= (normalize (first e)) norm)) *memory*)
                      (incf replaced)
                      (incf added))
                  (setf *memory*
                        (cons (if (= (length pair) 4)
                                  pair
                                  (list (first pair) (second pair) nil 1.0))
                              (remove-if (lambda (e) (string= (normalize (first e)) norm)) *memory*))))))))
      (error (e) (format t "⚠ failed to read ~a: ~a~%" path e)))
    (format t "pairs: +~a new, ~a replaced  <- ~a~%" added replaced path)))

(defun import-corpus (path)
  "add the file's lines to the markov corpus"
  (uiop:run-program (list "python3" (namestring *markov-script*) "learn-file" path)
                    :output :string :ignore-error-status t)
  (format t "corpus updated  <- ~a~%" path))

(dolist (f (uiop:command-line-arguments))
  (if (uiop:string-suffix-p (string-downcase f) ".txt")
      (import-corpus f)
      (import-pairs f)))

(save-memory)
(format t "total in memory: ~a pairs~%" (length *memory*))
