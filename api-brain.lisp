;;; Mark v1.0-web — wrapper for the web panel and plugins (don't touch the core core.lisp!)
;;; Run:  sbcl --script api-brain.lisp
;;;
;;; Protocol (stdin line -> stdout line):
;;;   at startup                   -> READY
;;;   a normal line                -> EXACTLY one answer line (newlines -> \n)
;;;   "LEARN<TAB>question<TAB>answer"  -> OK  (ERR if the format is broken)
;;;   "exit"                       -> quit
(require :asdf)
(load (merge-pathnames "core.lisp" *load-pathname*))

(load-memory)
(load-macros)
(load-codes)
(load-personas)
(load (merge-pathnames "eliza2.lisp" *load-pathname*))
(load-agent-state)

;; escape newlines so the answer fits on a single line
(defun esc (s)
  (when s
    (with-output-to-string (o)
      (loop for c across s do
        (case c
          (#\Newline (write-string "\\n" o))
          (#\Tab     (write-string "\\t" o))
          (otherwise (write-char c o)))))))

;; reverse transform: \n / \t -> real newlines and tabs
(defun unesc (s)
  (with-output-to-string (o)
    (loop for i from 0 below (length s)
          for c = (char s i)
          do (if (and (char= c #\\) (< (1+ i) (length s))
                     (member (char s (1+ i)) '(#\n #\t)))
                 (progn
                   (incf i)
                   (write-char (if (char= (char s i) #\n) #\Newline #\Tab) o))
                 (write-char c o)))))

(defun handle-learn (rest)
  "REST = \"question<TAB>answer\" -> remember the pair, prints OK/ERR"
  (let ((tab (position #\Tab rest)))
    (if (and tab (> tab 0) (< (1+ tab) (length rest)))
        (progn
          (remember (unesc (subseq rest 0 tab))
                    (unesc (subseq rest (1+ tab)))
                    1.0 nil)
          (format t "OK~%"))
        (format t "ERR~%"))))

(format t "READY~%")
(finish-output)

(loop for line = (read-line *standard-input* nil nil) while line do
  (let ((l (string-left-trim '(#\Newline #\Space #\Tab) line)))
    (cond
      ((string-equal l "exit") (return))
      ((uiop:string-prefix-p "LEARN" l)
       (handle-learn (string-left-trim '(#\Tab) (subseq l 5)))
       (finish-output))
      ((string= l "") nil)
      (t
       ;; Tools (improvise, stats, rules...) don't return a string, they print.
       ;; So we capture their output in a stream and use it as the answer if
       ;; process-message returned nothing. Core's service noise stays out of stdout.
       (let* ((out (make-string-output-stream))
              (ans (let ((*standard-output* out))
                     (process-message l nil t)))
              (printed (string-trim '(#\Newline #\Space #\Tab)
                                    (get-output-stream-string out)))
              (text (or ans printed)))
         (when (> (length text) 2000)          ; long reports — keep the tail
           (setf text (subseq text (- (length text) 2000))))
         (format t "~a~%" (esc text))
         (finish-output))))))
