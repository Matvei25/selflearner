;;; MARK core.lisp — the brain (memory + tools + process-message)
;;; Loaded from brain.lisp (chat) and selfchat.lisp (self-dialogue)

(require :asdf)

(defvar *memory-file* (merge-pathnames "memory.lisp" *load-pathname*))
(defvar *self-dir* (uiop:pathname-directory-pathname *load-pathname*))
(defvar *markov-script* (merge-pathnames "markov.py" *load-pathname*))
(defvar *lexicon-script* (merge-pathnames "lexicon.py" *load-pathname*))

;; ---------- LANGUAGE (RU/EN as data; see lang.lisp) ----------
(load (merge-pathnames "lang.lisp" *self-dir*))
(defvar *memory* '())        ; ((question answer confidence) ...)
(defvar *guess-count* 0)
(defvar *last-q* nil)        ; last question, so a correction knows where to write
(defvar *temperature* 1.2)   ; base generation temperature (>1 — more diverse)
(defvar *version* "v1.1")             ; project version shown in banner/help
(defvar *creativity* t)                ; v1.0: creativity bursts enabled?
(defparameter *temp-spike* 0.6)        ; how much the temperature jumps in a burst
(defparameter *temp-spike-chance* 0.18) ; burst probability per generation

(defun effective-temperature ()
  "temperature for this call: sometimes it jumps — a \"creativity burst\" (v1.0)"
  (if (and *creativity* (< (random 1.0) *temp-spike-chance*))
      (+ *temperature* *temp-spike*)
      *temperature*))
(defvar *macros* '())        ; ((name (params...) template [auto]) ...) — declared up front
(defvar *codes* '())         ; ((name (args...) "body") ...) — declared up front

;; ---------- persona (v0.9: mark becomes a character) ----------
(defvar *personas* '())          ; registry: ((name (trait...)) ...)
(defvar *persona* nil)           ; name of the active persona or nil
(defvar *persona-memory* '())    ; active persona memory (question answer call confidence)
(defvar *personas-file* (merge-pathnames "persons.lisp" *load-pathname*))

;; ---------- memory ----------

(defun load-memory ()
  (setf *memory* '())
  (when (probe-file *memory-file*)
    (handler-case
        (with-open-file (in *memory-file* :direction :input)
          ;; read ALL forms (not just the first) and merge them
          (loop for form = (read in nil :eof)
                until (eq form :eof)
                do (when (listp form)
                     (setf *memory* (append *memory* form)))))
      (error (e)
        ;; broken file — don't stay silent: backup + warning
        (format t "~&⚠ memory cannot be read (~a)~%  backing up to memory.lisp.broken~%" e)
        (handler-case
            (uiop:run-program (list "cp" (namestring *memory-file*)
                                    (namestring (merge-pathnames "memory.lisp.broken" *load-pathname*)))
                              :output :string :ignore-error-status t)
          (error () nil))
        (setf *memory* '()))))
  ;; migration: pairs -> (question answer call confidence), triples -> quads
  (setf *memory*
        (mapcar (lambda (e)
                  (cond
                    ((= (length e) 2) (list (first e) (second e) nil 1.0))
                    ((= (length e) 3) (list (first e) (second e) nil (third e)))
                    (t e)))
                *memory*)))

(defun save-memory ()
  "save memory. guard: never overwrite a non-empty file with empty memory"
  (let ((has-data (and (probe-file *memory-file*)
                       (handler-case
                           (with-open-file (in *memory-file*)
                             (not (eq (read in nil :eof) :eof)))
                         (error () nil)))))
    (unless (and (null *memory*) has-data)
      (with-open-file (out *memory-file* :direction :output :if-exists :supersede)
        (with-standard-io-syntax
          (let ((*print-case* :downcase) (*print-pretty* t))
            (prin1 *memory* out)))))))

(defun persist-memory ()
  "save memory where it currently lives (persona or shared)"
  (if *persona*
      (persona-save-memory *persona*)
      (save-memory)))

;; ---------- utilities ----------

(defun cjk-char-p (c)
  "CJK ideograph — written without spaces, so normalize splits it per character"
  (let ((k (char-code c)))
    (or (<= #x3400 k #x4DBF) (<= #x4E00 k #x9FFF) (<= #xF900 k #xFAFF))))

(defun squeeze-spaces (s)
  "collapse runs of spaces to one (CJK padding + typed double spaces)"
  (with-output-to-string (o)
    (let ((prev nil))
      (loop for c across s do
        (unless (and (char= c #\Space) prev (char= prev #\Space))
          (write-char c o))
        (setf prev c)))))

(defun normalize (text)
  "lowercase, keep letters/digits/spaces, and put spaces around every CJK character"
  (let ((clean (remove-if-not (lambda (c)
                                (or (alphanumericp c) (alpha-char-p c) (char= c #\Space)))
                              (string-downcase text))))
    ;; squeeze runs of spaces: CJK padding produces " 我  想 ", and rule patterns
    ;; like "我 想" must match with a single space
    (squeeze-spaces
     (with-output-to-string (o)
       (loop for c across clean do
         (progn
           (when (cjk-char-p c) (write-char #\Space o))
           (write-char c o)
           (when (cjk-char-p c) (write-char #\Space o))))))))

(defun text-lang (text)
  "guess the language of a phrase by its script (nil when nothing is recognisable)"
  (let ((cyr 0) (cjk 0) (arb 0) (lat 0))
    (loop for c across text do
      (let ((code (char-code c)))
        (cond ((<= #x0400 code #x04FF) (incf cyr))
              ((<= #x4E00 code #x9FFF) (incf cjk))
              ((<= #x0600 code #x06FF) (incf arb))
              ((or (<= 65 code 90) (<= 97 code 122)) (incf lat)))))
    (let ((best (max cyr cjk arb lat)))
      (cond ((zerop best) nil)
            ((= best cyr) :ru)
            ((= best cjk) :zh)
            ((= best arb) :ar)
            (t :en)))))

(defun words (text)
  (remove-if (lambda (w) (member w (lang-stop-all) :test #'string=))
             (remove "" (uiop:split-string (normalize text) :separator '(#\Space)) :test #'string=)))

(defun words-all (text)
  "all words without stop-word filtering"
  (remove "" (uiop:split-string (normalize text) :separator '(#\Space)) :test #'string=))

;; ---------- TOOLS ----------

(defun recall-in (q mem)
  "find the best answer by word overlap in a given list (an entry or nil)"
  (let ((qw (or (words q) (words-all q))) (best nil) (best-score 0))
    (dolist (entry mem)
      ;; skip self-repeats (question => same question) — garbage from guesses
      (unless (string-equal (first entry) (second entry))
        (let* ((mw (words (first entry)))
               (score (length (intersection qw (or mw (words-all (first entry))) :test #'string=))))
          ;; v0.5: on an equal match the MORE confident entry wins
          (when (or (> score best-score)
                    (and (= score best-score) (>= best-score 1)
                         (> (fourth entry) (fourth best))))
            (setf best entry best-score score)))))
    (when (and best (>= best-score 1)) best)))

(defun recall (q)
  "find the best answer: first in persona memory (if any), then in the shared one.
If nothing matches, retry with the question translated through the parallel
corpus (EN/RU/ZH/AR) so one shared memory works across all four languages."
  (or (recall-in q *persona-memory*)
      (recall-in q *memory*)
      (let ((ex (lex-expand q)))
        (when (and ex (not (string= ex "")))
          (let ((q2 (concatenate 'string q " " ex)))
            (or (recall-in q2 *persona-memory*)
                (recall-in q2 *memory*)))))))

(defun remember (q a &optional (conf 1.0) (verbose t))
  "remember a pair (overwrites the same question). if a persona is active — into its memory"
  (let ((norm (normalize q)))
    (if *persona*
        (progn
          (setf *persona-memory*
                (cons (list q a nil conf)
                      (remove-if (lambda (e) (string= (normalize (first e)) norm)) *persona-memory*)))
          (persona-save-memory *persona*))
        (progn
          (setf *memory*
                (cons (list q a nil conf)
                      (remove-if (lambda (e) (string= (normalize (first e)) norm)) *memory*)))
          (save-memory))))
  (when verbose
    (format t "remembered: ~a => ~a~%" q a)))

(defun forget (q)
  (let ((norm (normalize q)))
    (if *persona*
        (let ((before (length *persona-memory*)))
          (setf *persona-memory*
                (remove-if (lambda (e) (string= (normalize (first e)) norm)) *persona-memory*))
          (persona-save-memory *persona*)
          (format t "forgot ~a entries~%" (- before (length *persona-memory*))))
        (let ((before (length *memory*)))
          (setf *memory*
                (remove-if (lambda (e) (string= (normalize (first e)) norm)) *memory*))
          (save-memory)
          (format t "forgot ~a entries~%" (- before (length *memory*)))))))

;; ---------- v0.5: feedback + / - ----------

(defvar *praise-count* 0)
(defvar *critic-count* 0)

(defun current-entry ()
  "find the entry mark used last (by *last-q*) — in the persona and in the shared memory"
  (when *last-q*
    (let ((norm (normalize *last-q*)))
      (or (find-if (lambda (e) (string= (normalize (first e)) norm)) *persona-memory*)
          (find-if (lambda (e) (string= (normalize (first e)) norm)) *memory*)))))

(defun praise ()
  "plus: the answer worked — reinforce the entry (confidence -> 1.0)"
  (let ((entry (current-entry)))
    (cond
      ((null entry)
       (format t "nothing to praise — wait for an answer first~%"))
      (t
       (setf (fourth entry) 1.0)
       (incf *praise-count*)
       (persist-memory)
       (format t "👍 remembered what worked: ~a => ~a [exact]~%"
               (first entry) (second entry))))))

(defun criticize ()
  "minus: the answer failed — lower the confidence; weak entries are dropped"
  (let ((entry (current-entry)))
    (cond
      ((null entry)
       (format t "nothing to criticize — wait for an answer first~%"))
      ((<= (or (fourth entry) 0.0) 0.4)
       ;; the guess didn't work — discard it entirely
       (let ((q (first entry)))
         (forget q)
         (incf *critic-count*)
         (format t "👎 discarded the guess: ~a~%" q)))
      (t
       (setf (fourth entry) 0.2)
       (incf *critic-count*)
       (persist-memory)
       (format t "👎 lowered confidence: ~a => ~a [guess]~%"
               (first entry) (second entry))))))

(defun markov-env ()
  "one shared corpus for all languages; MARKOV_LANG makes the chain stay inside the
active alphabet"
  (list (format nil "MARKOV_LANG=~a" (string-downcase (symbol-name *lang*)))))

(defun improvise-run (seed)
  "one markov generation at the current temperature"
  (let ((args (if *persona*
                  (list "python3" (namestring *markov-script*) "persona-generate"
                        *persona* (or seed "ага") (format nil "~a" (effective-temperature)))
                  (list "python3" (namestring *markov-script*) "generate"
                        (or seed "ага") (format nil "~a" (effective-temperature))))))
    (let ((out (uiop:run-program args :output :string :ignore-error-status t
                                 :environment (markov-env))))
      (if (uiop:emptyp out) "" (string-trim '(#\Newline #\Space) out)))))

(defun lex-expand (text)
  "translate the words of a question into the active language, using the
PARALLEL corpus as a dictionary (lexicon.py). empty string when it cannot guess."
  (let* ((out (uiop:run-program (list "python3" (namestring *lexicon-script*) "expand"
                                      (or text "") "all")
                                :output :string :ignore-error-status t
                                :environment (markov-env))))
    (if (uiop:emptyp out) "" (string-trim '(#\Newline #\Space) out))))

(defun improvise (&optional (seed "ага"))
  "generate text with a markov chain (with temperature).
if a persona is active — generate in its style from its corpus.

An explicit seed is honoured strictly: a dead end returns an empty string (the
caller decides what to say) instead of echoing the seed or jumping to a random
phrase — a random phrase as an answer is worse than an honest i-don-t-know.
An empty seed means say something of your own and starts from a random one."
  (let* ((s (or seed ""))
         (txt (improvise-run s)))
    (cond ((string= s "") (if (string= txt "") "..." txt))
          ((or (string= txt "") (string-equal txt s)) "")
          (t txt))))

(defun absorb (text)
  "absorb text into the corpus — learns from everything it hears"
  (uiop:run-program (list "python3" (namestring *markov-script*) "learn" text)
                    :output :string :ignore-error-status t))

;; ---------- v0.8: dreams — nightly memory consolidation ----------

(defvar *since-dream* 0)              ; utterances since the last dream
(defparameter *dream-every* 25)       ; mark falls asleep every this many utterances
(defparameter *dream-junk-conf* 0.5)  ; empty guesses below this confidence go to the trash
(defparameter *dream-sim* 0.75)       ; question similarity for merging (share of common words)

(defun dream-junk-p (e)
  "junk: empty/meaningless answer, echo question, or empty question"
  (let ((q (first e)) (a (second e)) (c (or (fourth e) 0.0)))
    (or (null a)
        (string= a "")
        (string-equal a "...")
        (string-equal (normalize q) (normalize a))
        (and (> (length (normalize a)) 2)
             (search (normalize a) (normalize q)))
        ;; unrated guess with zero shared words: a markov phrase, not an answer
        (and (< c 0.5)
             (null (intersection (words q) (words a) :test #'string=)))
        (and (< c *dream-junk-conf*) (null (words q))))))

(defun word-set (s)
  (remove-duplicates (words s) :test #'string=))

(defun word-jaccard (a b)
  "share of common words out of the union (0..1)"
  (let ((inter (intersection a b :test #'string=))
        (un (union a b :test #'string=)))
    (if (null un) 0.0 (/ (float (length inter)) (length un)))))

(defun dream-merge-similar (mem)
  "merge near-duplicates (similarity >= *dream-sim*), keeping the more confident entry"
  (let ((out '()) (merged 0))
    (dolist (e mem)
      (let ((twin (find-if (lambda (o)
                             (>= (word-jaccard (word-set (first o)) (word-set (first e)))
                                 *dream-sim*))
                           out)))
        (cond
          ((null twin) (push e out))
          ((> (or (fourth e) 0.0) (or (fourth twin) 0.0))
           (setf out (cons e (remove twin out)))   ; the more confident one displaces
           (incf merged))
          (t (incf merged)))))                      ; the already accepted twin is stronger — keep it
    (values (nreverse out) merged)))

(defun dream-dedup (mem)
  "drop exact duplicates by normalized question, keeping the most confident"
  (let ((seen '()) (out '()))
    (dolist (e mem)
      (let* ((k (normalize (first e)))
             (prev (assoc k seen :test #'string=)))
        (cond
          ((null prev) (push (cons k e) seen) (push e out))
          ((> (or (fourth e) 0.0) (or (fourth (cdr prev)) 0.0))
           (setf out (cons e (remove (cdr prev) out)))   ; displace the weak duplicate
           (setf (cdr prev) e)))))
    out))

(defun dream (&optional (verbose t))
  "v0.8 — nightly memory rebuild: junk out, similar questions merged,
duplicates collapsed. cleans the active persona's memory if any, otherwise the shared one"
  (let* ((before (length (if *persona* *persona-memory* *memory*)))
         (mem (remove-if #'dream-junk-p (if *persona* *persona-memory* *memory*)))
         (junk (- before (length mem))))
    (multiple-value-bind (mem2 merged) (dream-merge-similar mem)
      (let ((clean (dream-dedup mem2)))
        (if *persona*
            (progn (setf *persona-memory* clean) (persona-save-memory *persona*))
            (progn (setf *memory* clean) (save-memory)))
        (setf *since-dream* 0)
        (when verbose
          (say :dream junk merged before (length clean)))
        (length clean)))))

(defun stats ()
  (let ((guesses (count-if (lambda (e) (< (or (fourth e) 0.0) 0.9)) *memory*)))
    (say :stats (length *memory*) guesses *guess-count* *praise-count* *critic-count*)))

(defun show-memory ()
  (if (null *memory*)
      (say :memory-empty)
      (dolist (e *memory*)
        (say :memory-line (first e) (second e) (third e)
             (if (>= (fourth e) 0.9) (getf (lang-get :msgs) :conf-exact)
                 (if (>= (fourth e) 0.5) (getf (lang-get :msgs) :conf-near)
                     (getf (lang-get :msgs) :conf-guess)))))))

(defun parse-number (s)
  (handler-case (let ((v (read-from-string s))) (when (numberp v) v))
    (error () nil)))

(defun set-temp (x)
  (let ((v (parse-number x)))
    (if v
        (progn (setf *temperature* v) (format t "temperature: ~a~%" v))
        (format t "format: !temp 1.5~%"))))

(defun set-creativity (x)
  "control creativity bursts: empty — show; on/off; a number 0..1 — probability"
  (let ((a (string-trim " " (or x ""))))
    (cond
      ((string= a "")
       (format t "creativity: ~a (burst probability ~a, +~a to temperature)~%"
               (if *creativity* "on" "off") *temp-spike-chance* *temp-spike*))
      ((member a '("вкл" "on" "да") :test #'string-equal) (setf *creativity* t)
       (format t "creativity: on~%"))
      ((member a '("выкл" "off" "нет") :test #'string-equal) (setf *creativity* nil)
       (format t "creativity: off~%"))
      ((parse-number a) (setf *temp-spike-chance* (parse-number a))
       (format t "burst probability: ~a~%" (parse-number a)))
      (t (format t "format: (creativity on/off/0.2)~%")))))

(defvar *mark-fs-dir* (merge-pathnames "../mark-fs/" *self-dir*))
(defvar *make-tree-dir* (namestring (merge-pathnames "out/" *self-dir*)))

(defun make-tree (args)
  "scaffold a file tree via mark-fs: (tree query).
brain — lisp (mark-fs/core.lisp) emits JSON, hands — python (fs_builder.py) create the files."
  (let ((query (string-trim " " (or args ""))))
    (if (uiop:emptyp query)
        (format t "format: (tree what-to-build), e.g. (tree telegram bot)~%")
        (handler-case
            (let ((out (uiop:run-program
                        (list "bash" (namestring (merge-pathnames "fs_agent.sh" *mark-fs-dir*))
                              query (namestring (merge-pathnames "out/" *self-dir*)))
                        :output :string :ignore-error-status t)))
              (format t "~a~%" (string-trim '(#\Newline #\Space) out)))
          (error (e) (format t "mark-fs failed: ~a~%" e))))))

(defparameter *tools*
  '(("remember"  "remember: (remember question => answer)"     remember)
    ("recall"    "search: (recall question)"                    recall)
    ("improvise" "generate: (improvise [word])"            improvise)
    ("absorb"    "absorb text: (absorb text)"             absorb)
    ("dream"     "nightly memory rebuild (junk out, duplicates merged)"  dream)
    ("forget"    "forget: (forget question)"                   forget)
    ("stats"     "statistics"                                stats)
    ("memory"    "show all memory"                       show-memory)
    ("temp"      "generation temperature: (temp 1.5)"         set-temp)
    ("creativity" "creativity bursts: (creativity on/off/0.2)" set-creativity)
    ("tree" "scaffold a file tree (mark-fs): (tree query)" make-tree)
    ("goals" "agent goals and log (from disk): (goals)" agent-log-show)
    ("agent-clear" "wipe the agent's goals and log" agent-forget-state)
    ("macro"     "create a macro: (macro name (x) \"text {x}\")" add-macro)
    ("macros"    "show macros"                           show-macros)
    ("run"       "run a macro: (run name args)"     run-macro)
    ("macro-forget" "delete a macro: (macro-forget name)"     macro-forget)
    ("macro-learn"  "learn macros from memory"            macro-learn)
    ("code"      "define a function: (code name (x) \"(format nil ... x)\")" handle-code-form)
    ("codes"     "show functions"                           show-codes)
    ("code-forget" "delete a function: (code-forget name)"      code-forget)
    ("goal"      "give the agent a goal: (goal \"show report\")" agent-run)
    ("status"    "agent status"                           agent-status)
    ("log"       "agent action log"                    agent-log-show)
    ("stop"      "stop the agent"                          agent-stop)
    ("persona"         "enable/show/clear a persona: (persona name|[nothing]|-)" persona-cmd)
    ("persona-define"  "define a persona: (persona-define name traits...)" persona-define)
    ("personas"        "list personas"                         persona-list)
    ("persona-teach"   "feed a phrase into a persona: (persona-teach text)" persona-teach)
    ("persona-speak"   "generate in a persona's style: (persona-speak [word])" persona-speak)
    ("rules"     "who is alive, who is dead"               rules-show)
    ("evolve"    "hold the generation trial right now"      evolve-rules)
    ("revive"    "bring a dead rule back: (revive name)"    rule-revive)
    ("language"  "switch UI language: (language en|ru|zh|ar)"  lang-cmd)
    ("help"      "tool reference"                   help)))

(defun help ()
  (say :help-head *version*)
  (dolist (t* *tools*)
    (format t "  (~a ...) — ~a~%" (first t*) (or (tool-hint (first t*)) (second t*))))
  (say :help-foot1)
  (say :help-foot2)
  (say :help-foot3)
  (say :help-foot4))

(defun run-tool (name args)
  (let ((tool (find name *tools* :key #'first :test #'string-equal)))
    (if tool
        (let ((fn (third tool)))
          (cond
            ((eq fn 'remember)
             (let ((pos (search "=>" args)))
               (if pos
                   (remember (string-trim " " (subseq args 0 pos))
                             (string-trim " " (subseq args (+ pos 2))))
                   (say :format-remember))))
            ((eq fn 'recall)
             (let ((r (recall args)))
               (if r (format t "~a~%" (second r)) (say :recall-miss))))
            ((eq fn 'improvise)
             (format t "~a~%" (improvise (if (uiop:emptyp args) "ага" args))))
            ((eq fn 'absorb) (absorb args) (say :absorbed))
            ((eq fn 'forget) (forget args))
            ((eq fn 'set-temp) (set-temp args))
            ((eq fn 'set-creativity) (set-creativity args))
            ((eq fn 'make-tree) (make-tree args))
            ((eq fn 'add-macro)
             (let* ((arrow (search "=>" args))
                    (sp (position #\Space args))
                    (name (if sp (subseq args 0 sp) args))
                    (rest (if sp (string-trim " " (subseq args (1+ sp))) ""))
                    (lp (position #\( rest))
                    (rp (position #\) rest))
                    (params (if (and lp rp (> rp lp))
                                (remove "" (uiop:split-string (subseq rest (1+ lp) rp)
                                                              :separator '(#\Space)) :test #'string=)
                                '()))
                    (template (cond
                                (arrow (string-trim " " (subseq args (+ arrow 2))))
                                ((and lp rp (> rp lp)) (string-trim " " (subseq rest (1+ rp))))
                                (t rest))))
               (add-macro name params template)))
            ((eq fn 'run-macro)
             (let* ((sp (position #\Space args))
                    (name (if sp (subseq args 0 sp) args))
                    (rest (if sp (string-trim " " (subseq args (1+ sp))) "")))
               (run-macro name (if (uiop:emptyp rest)
                                   '()
                                   (uiop:split-string rest :separator '(#\Space))))))
            ((eq fn 'macro-forget) (macro-forget args))
            ((eq fn 'agent-run) (agent-run args))
            ((eq fn 'rule-revive) (rule-revive args))
            ((eq fn 'lang-cmd) (lang-cmd args))
            ((eq fn 'persona-cmd) (persona-cmd args))
            (t (funcall fn))))
        (say :no-tool))))

;; ---------- autonomous tool selection ----------

(defun detect-tool (text)
  "autonomous tool choice by keywords -> (name args) or nil"
  (let ((norm (normalize text)))
    (dolist (rule (lang-get :tool-rules) nil)
      (let ((pos (and (rule-alive-p "tool" (first rule)) (search (first rule) norm))))
        (when pos
          (rule-touch "tool" (first rule))
          (return-from detect-tool
            (list (second rule)
                  (string-trim " " (subseq norm (+ pos (length (first rule))))))))))))

(defun call-by-name (name args)
  "call a tool, macro, or user-defined function by name"
  (cond
    ((find name *tools* :key #'first :test #'string-equal)
     (run-tool name (format nil "~{~a~^ ~}" args)))
    ((assoc name *macros* :test #'string-equal)
     (format t "~a~%" (macro-expand name args)))
    ((assoc name *codes* :key #'first :test #'string-equal)
     (handler-case
         (format t "~a~%" (apply (symbol-function (intern (string-upcase name))) args))
       (error (e) (format t "call error: ~a~%" e))))
    (t (format t "no such tool, macro, or function: ~a~%" name))))

(defun handle-code-form (args)
  "handle (code name (args...) body) — raw objects, no conversion to string"
  (when (>= (length args) 2)
    (let* ((nm (first args))
           (params (second args))
           (body (if (> (length args) 2) (third args) ""))
           (name (string-downcase (if (stringp nm) nm (format nil "~a" nm))))
           (plist (if (listp params)
                      (mapcar (lambda (p) (string-downcase (format nil "~a" p))) params)
                      '()))
           (bstr (if (stringp body) body (format nil "~a" body))))
      (add-code name plist bstr))))

(defun str-args (items)
  "arg list -> a space-separated string (symbols lowercased, strings as is)"
  (format nil "~{~a~^ ~}"
          (mapcar (lambda (a)
                    (if (stringp a)
                        a
                        (string-downcase (format nil "~a" a))))
                  items)))

(defun execute-call (call)
  "run a call from a memory entry: (name args...) — a tool or a macro"
  (when (and (listp call) call)
    (let ((name (string-downcase (symbol-name (first call))))
          (args (rest call)))
      (call-by-name name (if (every #'stringp args)
                             args
                             (uiop:split-string (str-args args) :separator '(#\Space)))))))

;; ---------- ELIZA (classic 1966) ----------

(defun mirror (text)
  "mirror the phrase: I->you, my->your, me->you... (pairs come from lang)"
  (let ((repl (lang-get :mirror-pairs)))
    (format nil "~{~a~^ ~}"
            (mapcar (lambda (w)
                      (let ((hit (assoc w repl :test #'string=)))
                        (if hit (cdr hit) w)))
                    (words-all text)))))

(defun eliza-reply (text)
  "eliza reflexes: find a rule, mirror the phrase tail. nil if nothing fired"
  (let ((norm (normalize text)))
    (dolist (rule (lang-get :eliza-rules) nil)
      (let ((pos (and (rule-alive-p "eliza" (first rule)) (search (first rule) norm))))
        (when pos
          (rule-touch "eliza" (first rule))
          (let ((tail (string-trim " " (subseq norm (+ pos (length (first rule)))))))
            ;; always formatted: a template with ~a and no tail used to be
            ;; printed verbatim ("tell me more about ~a")
            (return-from eliza-reply
              (string-trim " " (format nil (second rule) (mirror tail))))))))))


;; ---------- RULES: LIFE AND DEATH (v0.7) ----------
;; every rule has health: it fired — it grows, it didn't fire for a generation — it drops.
;; at zero the rule dies (stops being applied), but it can be revived.

(defvar *rules-file* (merge-pathnames "rules.lisp" *self-dir*))
(defvar *rule-stat* '())        ; (((kind name) per-generation health total) ...)
(defvar *generation* 1)
(defvar *epoch-ticks* 0)
(defparameter *epoch-size* 20)      ; how many heard utterances make one generation
(defparameter *rule-max-hp* 3.0)
(defparameter *rule-reward* 0.5)
(defparameter *rule-decay* 1.0)

(defun rule-key (kind name)
  (list (string-downcase (format nil "~a" kind))
        (string-downcase (format nil "~a" name))))

(defun rule-entry (kind name)
  (assoc (rule-key kind name) *rule-stat* :test #'equal))

(defun rule-register (kind name)
  "birth: a rule enters the registry if it isn't there yet"
  (or (rule-entry kind name)
      (car (push (list (rule-key kind name) 0 (coerce *rule-max-hp* 'float) 0)
                 *rule-stat*))))

(defun rule-alive-p (kind name)
  (let ((e (rule-entry kind name)))
    (or (null e) (> (third e) 0))))

(defun rule-older-p (a b)
  (string< (format nil "~a/~a" (first (first a)) (second (first a)))
           (format nil "~a/~a" (first (first b)) (second (first b)))))

(defun rule-touch (kind name)
  "the rule fired — counter and health go up"
  (let ((e (rule-register kind name)))
    (incf (second e))
    (incf (fourth e))
    (setf (third e) (min (coerce *rule-max-hp* 'float)
                         (+ (third e) *rule-reward*)))))

(defun save-rules ()
  (handler-case
      (with-open-file (out *rules-file* :direction :output
                                       :if-exists :supersede
                                       :if-does-not-exist :create)
        (format out ";; mark's rules — health and statistics (his life)~%(~%")
        (dolist (e *rule-stat*)
          (format out " (~s ~a ~,2f ~a)~%" (first e) (second e) (third e) (fourth e)))
        (format out " (generation ~a))~%" *generation*))
    (error (e) (format t "~~ could not save rules: ~a~%" e))))

(defun load-rules ()
  (when (probe-file *rules-file*)
    (handler-case
        (with-open-file (in *rules-file*)
          (let ((data (read in nil nil)))
            (when (listp data)
              (setf *rule-stat*
                    (loop for item in data
                          when (and (listp item) (listp (first item)))
                            collect (list (first item) (second item)
                                          (coerce (third item) 'float) (fourth item))))
              (dolist (item data)
                (when (and (listp item) (eq (first item) 'generation))
                  (setf *generation* (second item)))))))
      (error (e) (format t "~~ could not read rules: ~a~%" e)))))

(defun evolve-rules (&optional (verbose t))
  "generation trial: whatever wasn't used loses health, at zero it dies"
  (let ((died '()) (survived 0))
    (dolist (e *rule-stat*)
      (if (> (second e) 0)
          (progn
            (incf survived)
            (setf (third e) (min (coerce *rule-max-hp* 'float)
                                 (+ (third e) *rule-reward*))))
          (progn
            (decf (third e) *rule-decay*)
            (when (<= (third e) 0)
              (setf (third e) 0.0)
              (push (second (first e)) died))))
      (setf (second e) 0))
    (setf *epoch-ticks* 0)
    (incf *generation*)
    (save-rules)
    (when verbose
      (format t "generation ~a: survived ~a, died ~a~@[ — ~{~a~^, ~}~]~%"
              *generation* survived (length died) (reverse died)))
    (values)))

(defun rules-show ()
  (if (null *rule-stat*)
      (format t "no rules in the registry~%")
      (progn
        (format t "rules — generation ~a, ~a utterances until the next trial~%"
                *generation* (max 0 (- *epoch-size* *epoch-ticks*)))
        (let ((live 0) (dead 0))
          (dolist (e (sort (copy-list *rule-stat*) #'rule-older-p))
            (let ((kind (first (first e)))
                  (name (second (first e)))
                  (hp (third e))
                  (total (fourth e)))
              (if (<= hp 0)
                  (progn
                    (incf dead)
                    (format t "  ☠ ~a/~a — dead (fired ~a times)~%" kind name total))
                  (progn
                    (incf live)
                    (format t "  ~a ~a/~a — health ~,1f, fired ~a~%"
                            (if (>= hp *rule-max-hp*) "alive" "weak") kind name hp total)))))
          (format t "alive: ~a, dead: ~a. revive: (revive name)~%" live dead)))))

(defun rule-revive (args)
  "bring a dead rule back to life: (revive name)"
  (let ((name (string-downcase (string-trim " " (format nil "~a" (or args ""))))))
    (if (uiop:emptyp name)
        (format t "format: (revive rule-name)~%")
        (let ((found '()))
          (dolist (e *rule-stat*)
            (when (string= (second (first e)) name)
              (setf (third e) (coerce *rule-max-hp* 'float))
              (setf (second e) 1)
              (push (first (first e)) found)))
          (if found
              (progn
                (save-rules)
                (format t "revived ~{~a~^, ~} — health ~a~%" found *rule-max-hp*))
              (format t "no rule named ~a~%" name))))))

(defun rule-tick ()
  "every heard utterance is a tick; at the generation boundary, the trial"
  (incf *epoch-ticks*)
  (when (>= *epoch-ticks* *epoch-size*)
    (evolve-rules t))
  (when (zerop (mod *epoch-ticks* 5))
    (save-rules)))

(defun rule-seed ()
  "seed the built-in rules into the registry — for BOTH languages, so switching keeps health"
  (dolist (tbl *lang-tables*)
    (dolist (r (getf (cdr tbl) :eliza-rules)) (rule-register "eliza" (first r)))
    (dolist (r (getf (cdr tbl) :tool-rules)) (rule-register "tool" (first r)))))

(load-rules)
(rule-seed)

;; ---------- MACROS ----------

(defvar *macros-file* (merge-pathnames "macros.lisp" *load-pathname*))
(defvar *macros* '())  ; ((name (params...) template) ...)

(defun load-macros ()
  (setf *macros* '())
  (when (probe-file *macros-file*)
    (handler-case
        (with-open-file (in *macros-file* :direction :input)
          (loop for form = (read in nil :eof)
                until (eq form :eof)
                do (when (listp form) (setf *macros* (append *macros* form)))))
      (error () nil))))

(defun save-macros ()
  (with-open-file (out *macros-file* :direction :output :if-exists :supersede)
    (with-standard-io-syntax
      (let ((*print-case* :downcase) (*print-pretty* t))
        (prin1 *macros* out)))))

(defun str-replace-all (old new s)
  "replace all occurrences of old with new in string s"
  (let ((pos (search old s)))
    (if pos
        (str-replace-all old new
                         (concatenate 'string (subseq s 0 pos) new
                                      (subseq s (+ pos (length old)))))
        s)))

(defun macro-expand (name args)
  "expand a macro: substitute args into the {parameter} template (case-insensitive)"
  (let ((m (assoc name *macros* :test #'string-equal)))
    (when m
      (let ((result (third m)))
        (loop for p in (second m)
              for a in args
              do (setf result (str-replace-all (format nil "{~a}" (string-downcase p))
                                               (format nil "~a" a) result))
                 (setf result (str-replace-all (format nil "{~a}" (string-upcase p))
                                               (format nil "~a" a) result)))
        result))))

(defun add-macro (name params template)
  (setf *macros* (cons (list (string-downcase name) params template)
                       (remove-if (lambda (m) (string-equal (first m) name)) *macros*)))
  (save-macros)
  (format t "macro ~a (~{~a~^ ~}) created~%" (string-downcase name) params))

(defun show-macros ()
  (if (null *macros*)
      (format t "no macros. !macro name (x) => text with {x}~%")
      (dolist (m *macros*)
        (format t "~a (~{~a~^ ~}) => ~a~%" (first m) (second m) (third m)))))

(defun run-macro (name args)
  (let ((exp (macro-expand name args)))
    (if exp
        (format t "~a~%" exp)
        (format t "no such macro: ~a~%" name))))

(defun macro-forget (name)
  (setf *macros* (remove-if (lambda (m) (string-equal (first m) name)) *macros*))
  (save-macros)
  (format t "macro ~a forgotten~%" name))

(defun macro-learn ()
  "macro learning: 'W X => answer' pairs become macros W(x) => answer"
  (let ((made 0))
    (dolist (entry *memory*)
      (let* ((qw (words-all (first entry)))
             (name (first qw)))
        (when (and name (= (length qw) 2)
                   (not (assoc name *macros* :test #'string-equal)))
          (push (list name (list "x") (second entry) t) *macros*)  ; t = auto, does not hijack the dialogue
          (incf made))))
    (save-macros)
    (format t "macros learned: ~a~%" made)))

(defun try-macro-call (text)
  "if the text starts with a HAND-made macro name — expand it with the rest as args"
  (let ((words (words-all text)))
    (when words
      (let ((m (assoc (first words) *macros* :test #'string-equal)))
        (when (and m (not (fourth m)))  ; auto-macros do not hijack the dialogue
          (macro-expand (first words) (rest words)))))))

;; ---------- SELF-PROGRAMMING (functions on the fly) ----------

(defvar *codes-file* (merge-pathnames "codes.lisp" *load-pathname*))
(defvar *codes* '())  ; ((name (args...) "body-expression") ...)

(defun load-codes ()
  (setf *codes* '())
  (when (probe-file *codes-file*)
    (handler-case
        (with-open-file (in *codes-file* :direction :input)
          (loop for form = (read in nil :eof)
                until (eq form :eof)
                do (when (listp form) (setf *codes* (append *codes* form)))))
      (error () nil)))
  ;; compile the saved functions
  (dolist (c *codes*)
    (compile-code c)))

(defun save-codes ()
  (with-open-file (out *codes-file* :direction :output :if-exists :supersede)
    (with-standard-io-syntax
      (let ((*print-case* :downcase) (*print-pretty* t))
        (prin1 *codes* out)))))

(defun compile-code (c)
  "build a defun from (name (args) body) and eval it"
  (handler-case
      (let ((form (read-from-string
                   (format nil "(defun ~a (~{~a~^ ~}) ~a)"
                           (first c) (second c) (third c)))))
        (eval form)
        t)
    (error (e) (format t "⚠ code failed to compile: ~a~%" e) nil)))

(defun add-code (name params body)
  (setf *codes* (cons (list (string-downcase name) params body)
                      (remove-if (lambda (c) (string-equal (first c) name)) *codes*)))
  (if (compile-code (list (string-downcase name) params body))
      (progn (save-codes) (format t "function ~a (~{~a~^ ~}) defined~%" (string-downcase name) params))
      (format t "function not saved~%")))

(defun show-codes ()
  (if (null *codes*)
      (format t "no functions. (code name (x) \"(format nil ... x)\")~%")
      (dolist (c *codes*)
        (format t "~a (~{~a~^ ~}) => ~a~%" (first c) (second c) (third c)))))

(defun code-forget (name)
  (setf *codes* (remove-if (lambda (c) (string-equal (first c) name)) *codes*))
  (save-codes)
  (format t "function ~a forgotten~%" name))

;; ---------- REAL AGENT: goals, planner, loop ----------

(defvar *agent-goals* '())  ; goal queue (strings)
(defvar *agent-plan* '())   ; current plan: (("tool" "args") ...)
(defvar *agent-log* '())    ; action log
(defvar *agent-busy* nil)

;; v1.0: AUTONOMY — goals and log live on disk between sessions
(defvar *agent-state-file* (merge-pathnames "agent-state.lisp" *self-dir*))

(defun save-agent-state ()
  "save goals and log to disk (so Mark remembers them between runs)"
  (handler-case
      (with-open-file (out *agent-state-file* :direction :output :if-exists :supersede)
        (with-standard-io-syntax
          (let ((*print-case* :downcase) (*print-pretty* t))
            (prin1 (list :goals *agent-goals* :log *agent-log*) out))))
    (error (e) (format t "⚠ could not save agent state: ~a~%" e))))

(defun load-agent-state ()
  "load goals and log from disk (called on startup)"
  (when (probe-file *agent-state-file*)
    (handler-case
        (with-open-file (in *agent-state-file*)
          (let ((st (read in nil nil)))
            (when (listp st)
              (setf *agent-goals* (or (getf st :goals) '())
                    *agent-log* (or (getf st :log) '())))))
      (error (e) (format t "⚠ could not read agent state: ~a~%" e)))))

(defun agent-forget-state ()
  "wipe goals and log (and on disk)"
  (setf *agent-goals* '() *agent-log* '())
  (save-agent-state)
  (format t "agent state wiped~%"))

(defun log-agent (fmt &rest args)
  "log an action, print it, and save to disk"
  (push (apply #'format nil fmt args) *agent-log*)
  (format t "  [agent] ~a~%" (apply #'format nil fmt args))
  (save-agent-state))

(defun agent-think (goal)
  "PLANNER: goal -> a sequence of tools (word heuristics)"
  (let ((g (normalize goal)))
    (cond
      ((or (search "report" g) (search "отчет" g)
           (search "покажи всё" g) (search "сколько" g))
       '(("stats" "") ("macros" "") ("codes" "") ("memory" "")))
      ((or (search "learn" g) (search "обучись" g)
           (search "выучи" g) (search "тренир" g))
       '(("macro-learn" "") ("dream" "") ("stats" "")))
      ((or (search "clean" g) (search "прибери" g)
           (search "убери" g) (search "порядок" g))
       '(("dream" "") ("stats" "")))
      ((or (search "поговори" g) (search "сам с собой" g))
       '(("improvise" "привет") ("stats" "")))
      (t '(("help" "") ("stats" ""))))))

(defun agent-step ()
  "one loop step: execute the first plan item"
  (if (null *agent-plan*)
      (progn
        (setf *agent-busy* nil)
        (format t "~%  [agent] ✔ goal complete~%")
        nil)
      (let* ((step (pop *agent-plan*))
             (tool (first step))
             (args (second step)))
        (log-agent "step: (~a ~a)" tool args)
        (call-by-name tool (if (uiop:emptyp args)
                               '()
                               (uiop:split-string args :separator '(#\Space))))
        t)))

(defun agent-run (goal)
  "FULL CYCLE: plan -> run the steps (max 10, so it doesn't loop)"
  (setf *agent-goals* (append *agent-goals* (list goal)))
  (setf *agent-plan* (agent-think goal))
  (setf *agent-busy* t)
  (log-agent "goal: ~a" goal)
  (format t "  [agent] plan: ~{~a~^, ~}~%" (mapcar #'first *agent-plan*))
  (loop repeat 10 while *agent-busy* do (agent-step))
  (when *agent-busy*
    (setf *agent-busy* nil)
    (format t "  [agent] step limit — plan truncated~%")))

(defun agent-status ()
  (format t "goals queued: ~a~%plan: ~a~%busy: ~a~%"
          (length *agent-goals*) *agent-plan* *agent-busy*))

(defun agent-log-show ()
  (if (null *agent-log*)
      (format t "log is empty — the agent hasn't done anything yet~%")
      (dolist (e (reverse *agent-log*)) (format t "~a~%" e))))

(defun agent-stop ()
  (setf *agent-plan* '() *agent-busy* nil)
  (save-agent-state)
  (format t "agent stopped~%"))

;; ---------- PERSONAS (mark becomes a character) ----------

(defun load-personas ()
  (setf *personas* '())
  (when (probe-file *personas-file*)
    (handler-case
        (with-open-file (in *personas-file* :direction :input)
          (loop for form = (read in nil :eof)
                until (eq form :eof)
                do (when (listp form) (setf *personas* (append *personas* form)))))
      (error () nil))))

(defun save-personas ()
  (with-open-file (out *personas-file* :direction :output
                       :if-exists :supersede :if-does-not-exist :create)
    (with-standard-io-syntax
      (let ((*print-case* :downcase) (*print-pretty* t))
        (prin1 *personas* out)))))

(defun person-memory-file (name)
  (merge-pathnames (format nil "memory_~a.lisp"
                           (string-downcase (string-trim " " name)))
                   *self-dir*))

(defun persona-load-memory (name)
  (let ((f (person-memory-file name)))
    (setf *persona-memory* '())
    (when (probe-file f)
      (handler-case
          (with-open-file (in f :direction :input)
            (loop for form = (read in nil :eof)
                  until (eq form :eof)
                  do (when (listp form) (setf *persona-memory* (append *persona-memory* form)))))
        (error () nil)))
    ;; migration 2/3 -> 4 (question answer call confidence)
    (setf *persona-memory*
          (mapcar (lambda (e)
                    (cond ((= (length e) 2) (list (first e) (second e) nil 1.0))
                          ((= (length e) 3) (list (first e) (second e) nil (third e)))
                          (t e)))
                  *persona-memory*))))

(defun persona-save-memory (name)
  (with-open-file (out (person-memory-file name) :direction :output
                       :if-exists :supersede :if-does-not-exist :create)
    (with-standard-io-syntax
      (let ((*print-case* :downcase) (*print-pretty* t))
        (prin1 *persona-memory* out)))))

(defun find-persona (name)
  (assoc name *personas* :test #'string-equal))

(defun persona-define (name &rest traits)
  "define/overwrite a persona: (persona-define name [traits ...])"
  (let ((n (string-downcase (string-trim " " name))))
    (setf *personas*
          (cons (list n (mapcar #'string-downcase traits))
                (remove-if (lambda (p) (string-equal (first p) n)) *personas*)))
    (save-personas)
    (format t "persona ~a defined: ~{~a~^, ~}~%" n traits)))

(defun persona-set (name)
  "activate a persona (load its memory). if missing — creates an empty one"
  (let ((n (string-downcase (string-trim " " name))))
    (when *persona* (persona-save-memory *persona*))
    (unless (find-persona n) (persona-define n))
    (setf *persona* n)
    (persona-load-memory n)
    (format t "persona: ~a (remembers ~a pairs)~%" n (length *persona-memory*))))

(defun persona-clear ()
  (when *persona* (persona-save-memory *persona*))
  (setf *persona* nil *persona-memory* '())
  (format t "persona cleared~%"))

(defun persona-current ()
  (if *persona*
      (let ((p (find-persona *persona*)))
        (format t "active persona: ~a" *persona*)
        (when (and p (second p)) (format t " (~{~a~^, ~})" (second p)))
        (format t "~%remembers ~a pairs.~%memory:~%" (length *persona-memory*))
        (dolist (e *persona-memory*)
          (format t "  ~a => ~a [~a]~%" (first e) (second e)
                  (if (>= (fourth e) 0.9) "exact"
                      (if (>= (fourth e) 0.5) "almost" "guess")))))
      (format t "no persona set~%")))

(defun persona-list ()
  (if (null *personas*)
      (format t "no personas. (persona-define name traits)~%")
      (dolist (p *personas*)
        (format t "~a~@[ (~{~a~^, ~})~]~%" (first p) (second p)))))

(defun persona-teach (text)
  "teach the active persona a phrase (into its corpus). e.g. (persona-teach hello friend)"
  (uiop:run-program (list "python3" (namestring *markov-script*) "persona-learn"
                          (or *persona* "никто") text)
                    :output :string :ignore-error-status t)
  (format t "persona ~a absorbed the phrase~%" (or *persona* "никто")))

(defun persona-speak (&optional (seed "ага"))
  "generate a line in the active persona's style (from its corpus)"
  (let ((out (uiop:run-program (list "python3" (namestring *markov-script*)
                                     "persona-generate" (or *persona* "никто")
                                     (or seed "ага") (format nil "~a" (effective-temperature)))
                               :output :string :ignore-error-status t)))
    (if (uiop:emptyp out) "..." (string-trim '(#\Newline #\Space) out))))

(defun persona-cmd (args)
  "handle (persona ...): empty — show the current one; -/none — clear; otherwise — enable"
  (let ((a (string-trim " " (or args ""))))
    (cond
      ((string= a "") (persona-current))
      ((or (string-equal a "-") (string-equal a "none") (string-equal a "снять"))
       (persona-clear))
      (t (persona-set a)))))

;; ---------- message handling ----------

(defun process-message (l &optional (verbose t) (learn t))
  "process one message. prints the reply if verbose, returns the reply string (or nil)
learn=nil — don't absorb into the corpus (for selfchat, so it doesn't clutter the corpus with its own chatter)"
  (let ((l (string-trim '(#\Newline #\Space) l)))
    (cond
      ((string-equal l "exit") :exit)
      ((string-equal l "help") (help) nil)
      ((or (string-equal l "+") (string-equal l "плюс") (string-equal l "plus"))
       (praise) nil)
      ((or (string-equal l "-") (string-equal l "минус") (string-equal l "minus"))
       (criticize) nil)
      ((uiop:string-prefix-p "(" l)
       ;; Lisp form: (name args...)
       (handler-case
           (let ((form (read-from-string l)))
             (when (and (listp form) form)
               (let ((name (string-downcase (symbol-name (first form))))
                     (args (rest form)))
                 (if (string-equal name "code")
                     (handle-code-form args)
                     (call-by-name name (if (every #'stringp args)
                                            args
                                            (uiop:split-string (str-args args) :separator '(#\Space)))))))
             nil)
         (error () nil)))
      ((uiop:string-prefix-p "language " l) (lang-cmd (subseq l 9)) nil)
      ((string-equal l "") nil)
      ((or (uiop:string-prefix-p "правильно:" l) (uiop:string-prefix-p "correct:" l))
       (if *last-q*
           (remember *last-q* (string-trim " " (subseq l (if (uiop:string-prefix-p "правильно:" l) 10 8))))
           (format t "nothing to correct~%"))
       nil)
      (t
       ;; every utterance is a tick of rule life (v0.7)
       (rule-tick)
       ;; v0.8: every *dream-every* utterances mark falls asleep and rebuilds memory
       (incf *since-dream*)
       (when (>= *since-dream* *dream-every*) (dream))
       ;; autonomous tool choice by keywords
       (let ((tool (detect-tool l)))
         (if tool
             (progn
               (run-tool (first tool) (second tool))
               nil)
             (progn
               ;; answer in the language the user just wrote (the UI language
               ;; only sets the default; a Russian phrase must not get an English reply)
               (let ((det (text-lang l)))
                 (when (and det (not (eq det *lang*)) (> (length (words-all l)) 0))
                   (setf *lang* det)))
               ;; self-learning: everything it hears is absorbed (if learn)
               (when learn (absorb l))
               (let* ((hit (recall l))
                      (el (eliza-reply l))
                      (mx (try-macro-call l)))
                 (cond
                   ;; an explicit macro call — the highest priority
                   (mx
                    (setf *last-q* l)
                    (when verbose (format t "~a~%" mx))
                    mx)
                   ;; eliza beats a weak guess (conf < 0.5)
                   ((and el (or (null hit) (< (fourth hit) 0.5)))
                    (incf *guess-count*)
                    (setf *last-q* l)
                    (remember l el 0.4 nil)
                    (when verbose (format t "~a~%" el))
                    el)
                   ;; strong memory (conf >= 0.5)
                   (hit
                    (setf *last-q* (first hit))
                    (when verbose (format t "~a~%" (second hit)))
                    ;; tool call stored in the entry — after the answer
                    (when (third hit) (execute-call (third hit)))
                    (second hit))
                   ;; eliza without memory
                   (el
                    (incf *guess-count*)
                    (setf *last-q* l)
                    (remember l el 0.4 nil)
                    (when verbose (format t "~a~%" el))
                    el)
                   ;; markov guess
                   (t
                    (let* ((g0 (improvise (or (first (words l)) "ага")))
                           (g (cond ((not (string= g0 "")) g0)
                                    ;; dead-end seed: say something of its own from
                                    ;; the corpus (the noisy old behaviour, but it is
                                    ;; NOT stored in memory)
                                    (t (let ((n (improvise "")))
                                         (if (or (string= n "") (string= n "..."))
                                             (lang-text :dont-know)
                                             n))))))
                      (incf *guess-count*)
                      (setf *last-q* l)
                      ;; a markov phrase is NOT evidence of knowledge: storing it
                      ;; filled memory with pairs like (алё => еще раз) that later
                      ;; beat real answers. it only answers this turn.
                      (when verbose (format t "~a~%" g))
                      g)))))))))))
