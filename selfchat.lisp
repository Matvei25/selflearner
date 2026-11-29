;;; MARK1 and MARK2 talk to each other — a chat between two agents
;;; Run: ./selfchat.sh [number of steps]
;;; mark1 (temperature 1.0) and mark2 (temperature 1.6) — two personas,
;;; both share one brain (core.lisp) and one memory, learning from each other.

(require :asdf)
(load (merge-pathnames "core.lisp" *load-pathname*))

(load-memory)
(load-macros)
(load-codes)
(load-personas)

(defun rand-word (text)
  "a random first word from the text (as the generator seed), no stop words"
  (or (first (words text)) (first (words-all text)) "mark"))

(defun fresh-answer (q prev &optional (history '()))
  "generate an answer that doesn't repeat the question q, prev, or the recent history"
  (loop repeat 8
        for seed = (rand-word q) then (or (rand-word prev) (rand-word q))
        for c = (improvise (or seed ""))
        when (and (not (string= c ""))
                  (not (string-equal c q))
                  (not (string-equal c prev))
                  (not (member c history :test #'string-equal)))
          do (return c)
        finally (return (improvise ""))))  ; completely stuck — random phrase

(defun self-chat (&optional (n 10) (start "hi mark2, what shall we talk about"))
  (format t "=== mark1 and mark2 talk to each other — ~a steps ===~%" n)
  (let ((q start)
        (prev nil)
        (history '()))  ; the latest answers, to catch A->B->A->B loops
    (dotimes (i n)
      ;; mark1 asks, mark2 answers — and vice versa
      (let* ((mk1 (evenp i))
             (speaker (if mk1 "mark1" "mark2"))
             (answerer (if mk1 "mark2" "mark1")))
        ;; different personas: mark1 is calm, mark2 is wild
        (setf *temperature* (if mk1 1.0 1.6))
        (format t "~%[~a] ~a: ~a~%" (1+ i) speaker q)
        (let ((a (process-message q nil nil)))  ; learn=nil — don't pollute the corpus with our chit-chat
          (cond
            ;; looped, empty, repeated, or seen recently — take a fresh answer
            ((or (null a) (string= a "") (string-equal a q) (string-equal a prev)
                 (member a history :test #'string-equal))
             (setf a (fresh-answer q prev history)))
            ;; 25% of the time the answerer asks a counter-question
            ((< (random 100) 25)
             (setf a (format nil "and what is ~a?" (rand-word prev)))))
          (format t "   ~a: ~a~%" answerer a)
          (setf prev a)
          (setf history (append (list a) history))
          (when (> (length history) 12)
            (setf history (subseq history 0 12)))
          (setf q a)))))
  (terpri)
  (format t "=== summary ===~%")
  (stats))

(let ((n (or (parse-integer (first (uiop:command-line-arguments)) :junk-allowed t) 10)))
  (self-chat n))
