;;;; MARK explore.lisp — selecting everything: memory, rules, macros, functions, personas
;;;;
;;;; Idea (ISLM applied to MARK):
;;;;   state  = a snapshot (memory, persona memory, rules, codes, macros, active persona)
;;;;   transition = a mutation of one part of that snapshot
;;;;   exam   = a set of pairs «question => expected answer», fitness is scored on it
;;;;   journal = all states with scores, any of them can be restored with (rollback N)
;;;;
;;;; Loads AFTER core.lisp. The core is not modified.
;;;;   sbcl --script brain.lisp
;;;;   then in the REPL: (load "explore.lisp")
;;;;
;;;; Commands:
;;;;   (exam)                       — show the exam
;;;;   (exam-from-memory [how-many])   — build an exam from memory: one question word -> answer
;;;;   (exam-add "question" "answer")
;;;;   (fitness)                         — score the current state
;;;;   (mutation)                        — make one random mutation and score it
;;;;   (generation [budget])             — beam search: mutations -> selection -> next generation
;;;;   (journal)                         — all states: id, mutation, score, parent
;;;;   (tree)                         — journal as a tree
;;;;   (rollback N)                        — restore state N
;;;;   (layers)                           — what actually is in the state (sizes)

(in-package :cl-user)

;;; ---------- exam ----------

(defvar *exam* '() "((question expected-answer) ...)")
(defvar *conf-step* 0.1)
(defvar *junk-conf* 0.5)
(defvar *merge-sim* 0.6)

(defun exam-add (q a)
  (setf *exam* (cons (list q a) (remove-if (lambda (p) (string= (normalize (first p)) (normalize q)))
                                           *exam*)))
  (format t "exam: ~a => ~a~%" q a))

(defun exam-from-memory (&optional (how-many 20))
  "Take pairs from memory and ask about a SINGLE word of the question — this tests generalization, not memorization."
  (setf *exam* '())
  (let ((pairs (subseq *memory* 0 (min how-many (length *memory*)))))
    (dolist (e pairs)
      (let* ((q (first e)) (a (second e))
             (ws (words q))
             (hint (or (first ws) (first (words-all q)))))
        (when (and hint a (not (string-equal hint a)))
          (push (list hint a) *exam*))))
    (setf *exam* (nreverse *exam*))
    (format t "exam built from memory: ~a questions~%" (length *exam*))
    (length *exam*)))

(defun exam ()
  (if (null *exam*)
      (format t "exam is empty. (exam-from-memory) or (exam-add \"question\" \"answer\")~%")
      (progn
        (format t "exam (~a):~%" (length *exam*))
        (dolist (p *exam*)
          (format t "  ~a => ~a~%" (first p) (second p)))
        (length *exam*))))

;;; ---------- state ----------

(defun layer-sizes (&optional (s (snapshot)))
  (format nil "memory ~a, persona-memory ~a, rules ~a, codes ~a, macros ~a"
          (length (nth 0 s)) (length (nth 1 s)) (length (nth 2 s))
          (length (nth 3 s)) (length (nth 4 s))))

(defun snapshot ()
  "Full state of the agent. Everything is lists, we copy so the past does not mutate."
  (list (copy-tree *memory*)
        (copy-tree *persona-memory*)
        (copy-tree *rule-stat*)
        (copy-tree *codes*)
        (copy-tree *macros*)
        *persona*))

(defun restore-state (s)
  (setf *memory* (copy-tree (nth 0 s)))
  (setf *persona-memory* (copy-tree (nth 1 s)))
  (setf *rule-stat* (copy-tree (nth 2 s)))
  (setf *codes* (copy-tree (nth 3 s)))
  (setf *macros* (copy-tree (nth 4 s)))
  (setf *persona* (nth 5 s))
  ;; recompile the functions from the codes — the body may have changed
  (dolist (c *codes*) (ignore-errors (compile-code c)))
  s)

;;; ---------- fitness ----------

(defun fitness-accuracy (mem)
  "Fraction of the exam that the agent answered with the expected answer."
  (if (null *exam*) 0.0
      (let ((ok 0))
        (dolist (p *exam*)
          (let ((hit (recall-in (first p) mem)))
            (when (and hit (string-equal (normalize (second hit)) (normalize (second p))))
              (incf ok))))
        (/ (float ok) (length *exam*)))))

(defun fitness (&optional (s (snapshot)) verbose)
  "Score = accuracy on the exam − penalty for bloated memory − penalty for dead weight."
  (let* ((mem (append (nth 0 s) (nth 1 s)))
         (acc (fitness-accuracy mem))
         (size (length mem))
         (dead (count-if (lambda (r) (<= (third r) 0)) (nth 2 s)))
         (score (- acc (* 0.002 size) (* 0.01 dead))))
    (when verbose
      (format t "  accuracy ~,2f  pairs ~a  dead rules ~a  => score ~,4f~%"
              acc size dead score))
    score))

;;; ---------- journal ----------

(defstruct (frame (:constructor make-frame (id mutation layer snapshot score parent)))
  id mutation layer snapshot score parent)

(defvar *journal* nil)
(defvar *next-id* 0)
(defvar *current* nil)

(defun record-frame (mutation layer s score parent)
  (let ((k (make-frame (incf *next-id*) mutation layer (copy-tree s) score parent)))
    (push k *journal*)
    (setf *current* k)
    k))

(defun frame (id) (find id *journal* :key #'frame-id))

(defun journal ()
  (format t "~%  id  layer    mutation                      score    parent~%")
  (dolist (k (reverse *journal*))
    (format t "  ~3d  ~7a  ~28a  ~,4f  ~@[~a~]~a~%"
            (frame-id k)
            (format nil "~a" (frame-layer k))
            (format nil "~a" (frame-mutation k))
            (frame-score k)
            (frame-parent k)
            (if (eq k *current*) "   <= here" "")))
  (length *journal*))

(defun tree (&optional (root nil))
  (let ((kids (make-hash-table)))
    (dolist (k *journal*)
      (push k (gethash (frame-parent k) kids)))
    (labels ((walk (k d)
               (format t "~%~a~a ~a  [~,4f]"
                       (make-string (* 2 d) :initial-element #\space)
                       (frame-id k) (frame-mutation k) (frame-score k))
               (dolist (c (gethash (frame-id k) kids)) (walk c (1+ d)))))
      (let ((starts (if root (list (frame root))
                        (remove-if (lambda (k) (frame-parent k)) (reverse *journal*)))))
        (dolist (k starts) (walk k 0))))
    (terpri)))

(defun rollback (id)
  (let ((k (frame id)))
    (unless k (error "no frame ~a" id))
    (restore-state (frame-snapshot k))
    (setf *current* k)
    (format t "rollback to ~a (~a), ~a~%" id (frame-mutation k) (layer-sizes))
    (frame-score k)))

;;; ---------- mutations ----------

(defvar *learn-from-exam* t  "allow mutations that 'learn a failed question'")
(defvar *explore-verbose* t)
(defvar *beam* 3)
(defvar *mutations-per-node* 14)

(defun random-of (lst) (and lst (nth (random (length lst)) lst)))

(defun pair-similarity (a b)
  (word-jaccard (or (words (first a)) (words-all (first a)))
                (or (words (first b)) (words-all (first b)))))

(defun short-text (s &optional (n 24))
  (subseq s 0 (min n (length s))))

(defun failures (mem)
  "Exam pairs that this memory answers incorrectly."
  (remove-if (lambda (p)
               (let ((hit (recall-in (first p) mem)))
                 (and hit (string-equal (normalize (second hit)) (normalize (second p))))))
             *exam*))

(defun mutate-memory (mem)
  "Random edit of memory. Returns (description . new-memory) or nil."
  (let ((op (random 5)))
    (cond
      ;; 1. confidence down/up
      ((and (= op 0) mem)
       (let* ((i (random (length mem)))
              (d (if (zerop (random 2)) *conf-step* (- *conf-step*)))
              (copy (copy-tree mem))
              (old (fourth (nth i copy)))
              (new (max 0.0 (min 1.0 (+ old d)))))
         (when (/= old new)
           (setf (fourth (nth i copy)) new)
           (cons (format nil "confidence ~a: ~,2f->~,2f" (short-text (first (nth i copy)) 16) old new)
                 copy))))
      ;; 2. drop junk
      ((and (= op 1) mem)
       (let ((junk (remove-if-not (lambda (e) (< (fourth e) *junk-conf*)) mem)))
         (when junk
           (let ((v (car junk)))
             (cons (format nil "drop junk: ~a" (short-text (first v) 20))
                   (remove v mem :test #'equal))))))
      ;; 3. merge two similar ones
      ((and (= op 2) (>= (length mem) 2))
       (let ((bi nil) (bj nil) (best +1.0))
         (dotimes (i (length mem))
           (loop for j from (1+ i) below (length mem) do
             (let ((sim (pair-similarity (nth i mem) (nth j mem))))
               (when (and (> sim best) (>= sim *merge-sim*))
                 (setf best sim bi i bj j)))))
         (when bi
           (let* ((a (nth bi mem))
                  (b (nth bj mem))
                  (keep (if (>= (fourth a) (fourth b)) a b))
                  (other (if (eq keep a) b a))
                  (merged (list (first keep) (second keep) (third keep)
                                (min 1.0 (+ (fourth keep) (fourth other)))))
                  (copy nil))
             (dotimes (i (length mem))
               (unless (or (= i bi) (= i bj))
                 (push (copy-tree (nth i mem)) copy)))
             (push merged copy)
             (cons (format nil "merge ~a + ~a" (short-text (first a) 14) (short-text (first b) 14))
                   (nreverse copy))))))
      ;; 4. learn a failed question (the exam as a teacher)
      ((and (= op 3) *learn-from-exam*)
       (let* ((bad (failures mem))
              (p (random-of bad)))
         (when p
           (let ((known (find (normalize (first p)) mem
                              :test #'string= :key (lambda (e) (normalize (first e))))))
             (unless known
               (cons (format nil "learn: ~a => ~a" (short-text (first p) 18) (short-text (second p) 14))
                     (cons (list (first p) (second p) nil 1.0) (copy-tree mem))))))))
      ;; 5. drop a pair that never won on the exam and is not needed
      ((and (= op 4) (> (length mem) 1))
       (let* ((needed (mapcar (lambda (p)
                                (let ((hit (recall-in (first p) mem)))
                                  (and hit (car hit))))
                              *exam*))
              (spare (remove-if (lambda (e) (member (first e) needed :test #'string=)) mem))
              (v (random-of spare)))
         (when v
           (cons (format nil "remove extra: ~a" (short-text (first v) 20))
                 (remove v mem :test #'equal))))))))

(defun mutate-rules (rp)
  (let ((op (random 2)) (copy nil))
    (cond
      ((and (= op 0) rp)
       (let ((dead (remove-if-not (lambda (r) (<= (third r) 0)) rp)))
         (when dead
           (setf copy (copy-tree rp))
           (setf (third (assoc (first (car dead)) copy :test #'equal)) *rule-max-hp*)
           (cons (format nil "revive ~a" (second (first (car dead)))) copy))))
      (rp
       (let* ((weak (first (sort (copy-tree rp) #'< :key #'third))))
         (setf copy (copy-tree rp))
         (setf (third (assoc (first weak) copy :test #'equal)) 0.0)
         (cons (format nil "kill ~a" (second (first weak))) copy))))))

(defun mutate-codes (codes)
  (when (> (length codes) 1)
    (let* ((i (random (length codes)))
           (copy (copy-tree codes)))
      (cons (format nil "remove function ~a" (first (nth i copy)))
            (remove (nth i copy) copy :test #'equal)))))

(defun apply-mutation (s m)
  "Build a new state from the old one with a single layer replaced."
  (let ((layer (car m)) (payload (cdr m)))
    (case layer
      (:memory (list payload (nth 1 s) (nth 2 s) (nth 3 s) (nth 4 s) (nth 5 s)))
      (:rules  (list (nth 0 s) (nth 1 s) payload (nth 3 s) (nth 4 s) (nth 5 s)))
      (:codes  (list (nth 0 s) (nth 1 s) (nth 2 s) payload (nth 4 s) (nth 5 s)))
      (t s))))

(defun random-mutation (s)
  "One random transition from state s: (description layer new-state) or nil."
  (let ((r (random 100)))
    (cond
      ((< r 60)
       (when (nth 0 s)
         (let ((m (mutate-memory (nth 0 s))))
           (when m (list (car m) :memory (apply-mutation s (cons :memory (cdr m))))))))
      ((< r 90)
       (let ((m (mutate-rules (nth 2 s))))
         (when m (list (car m) :rules (apply-mutation s (cons :rules (cdr m)))))))
      (t
       (let ((m (mutate-codes (nth 3 s))))
         (when m (list (car m) :codes (apply-mutation s (cons :codes (cdr m))))))))))

(defun all-mutations (&optional (s (snapshot)))
  "N random distinct candidate transitions from state s."
  (let ((out nil) (tries 0))
    (loop while (and (< (length out) *mutations-per-node*) (< tries (* 6 *mutations-per-node*)))
          do (incf tries)
             (let ((m (random-mutation s)))
               (when (and m (not (assoc (first m) out :test #'string=)))
                 (push m out))))
    out))

;;; ---------- transition and selection ----------

(defun add-frame (mutation layer s parent)
  (let* ((score (fitness s))
         (k (record-frame mutation layer s score parent)))
    (restore-state s)
    (when *explore-verbose*
      (format t "~%   ~a [~a] => ~,4f" mutation layer score))
    k))

(defun generation (&optional (budget 200))
  "Beam search over agent states: mutations -> score -> the best ones are expanded further."
  (unless *exam* (exam-from-memory))
  (unless *current*
    (record-frame 'start :state (snapshot) (fitness (snapshot) t) nil)
    (format t "start: ~a~%" (layer-sizes)))
  (let* ((base (frame-snapshot *current*))
         (base-score (frame-score *current*))
         (frontier (list (cons *current* 0)))
         (made 0))
    (loop while (and frontier (< made budget))
          do (let* ((item (pop frontier))
                    (k (car item))
                    (d (cdr item)))
               (let ((cands (all-mutations (frame-snapshot k))))
                 (let ((scored nil))
                   (dolist (c cands)
                     (when (>= made budget) (return))
                     (let* ((layer (second c))
                            (s (third c))
                            (sc (fitness s)))
                       (incf made)
                       (push (list sc c s) scored)))
                   ;; keep the best of this generation
                   (setf scored (sort scored #'> :key #'first))
                   (dotimes (i (min *beam* (length scored)))
                     (destructuring-bind (sc c s) (nth i scored)
                       (when (> sc (frame-score k))
                         (let ((nk (record-frame (first c) (second c) s sc
                                             (frame-id k))))
                           (push (cons nk (1+ d)) frontier)))))))))
    (let ((best (car (sort (copy-list *journal*) #'> :key #'frame-score))))
      (format t "~%states generated: ~a, best frame ~a with score ~,4f~%"
              made (frame-id best) (frame-score best))
      (if (> (frame-score best) base-score)
          (progn
            (restore-state (frame-snapshot best))
            (setf *current* best)
            (format t "accepted: ~a (~a), now ~a~%"
                    (frame-mutation best) (frame-layer best) (layer-sizes))
            (frame-score best))
          (progn
            (restore-state base)
            (setf *current* (frame (frame-parent best)))
            (format t "nothing better found — state unchanged~%")
            base-score)))))

(defun mutation ()
  (let* ((s (if *current* (frame-snapshot *current*) (snapshot)))
         (c (random-of (all-mutations s))))
    (unless c (format t "nothing to mutate~%") (return-from mutation nil))
    (let ((before (fitness s)) (k (add-frame (first c) (second c) (third c) (and *current* (frame-id *current*)))))
      (format t "~%~a => ~,4f (was ~,4f)~%" (first c) (frame-score k) before)
      (frame-score k))))

(defun layers ()
  (format t "~a~%" (layer-sizes))
  (format t "  exam: ~a questions, beam: ~a~%" (length *exam*) *beam*)
  (history-length))

(defun history-length () (length *journal*))

;;; ---------- hooking into the MARK chat ----------
;;; core.lisp parses «(command arguments)» through call-by-name, which looks in *tools*.
;;; We register there at load time — we do not modify the core.

(defun w-exam (&optional (arg ""))
  (declare (ignore arg))
  (when (null *exam*) (exam-from-memory))
  (exam)
  nil)

(defun w-fitness (&optional (arg ""))
  (declare (ignore arg))
  (fitness (snapshot) t)
  nil)

(defun w-generation (&optional (arg "150"))
  (generation (or (parse-integer (string-trim " " (string arg)) :junk-allowed t) 150))
  nil)

(defun w-journal (&optional (arg "")) (declare (ignore arg)) (journal) nil)
(defun w-state-tree (&optional (arg "")) (declare (ignore arg)) (tree) nil)
(defun w-save (&optional (arg ""))
  (declare (ignore arg))
  (handler-case (progn (persist-memory) (format t "memory saved to disk~%"))
    (error (e) (format t "not saved: ~a~%" e)))
  nil)

(defun w-layers (&optional (arg "")) (declare (ignore arg)) (layers) nil)

(defun w-rollback (&optional (arg ""))
  (let ((id (parse-integer (string-trim " " (string arg)) :junk-allowed t)))
    (if id (rollback id) (format t "frame number required: (rollback 12)~%")))
  nil)

(defun w-exam-add (&optional (arg ""))
  (let* ((s (string arg))
         (pos (search "=>" s)))
    (if pos
        (exam-add (string-trim " " (subseq s 0 pos))
                          (string-trim " " (subseq s (+ 2 pos))))
        (format t "format: (exam-add question => answer)~%")))
  nil)

(defun w-exam-from-memory (&optional (arg ""))
  (exam-from-memory (or (parse-integer (string-trim " " (string arg)) :junk-allowed t) 20))
  nil)

(defvar *explore-tools* nil "our commands that need arguments")

(defun connect-selection ()
  (dolist (entry '(("exam" "exam over memory: (exam)" w-exam)
                   ("exam-from-memory" "build an exam: (exam-from-memory 20)" w-exam-from-memory)
                   ("exam-add" "(exam-add question => answer)" w-exam-add)
                   ("fitness" "score the agent state: (fitness)" w-fitness)
                   ("generation" "select states: (generation 150)" w-generation)
                   ("journal" "all selection states: (journal)" w-journal)
                   ("state-tree" "selection tree: (state-tree)" w-state-tree)
                   ("rollback" "restore a state: (rollback 12)" w-rollback)
                   ("layers" "sizes of the state layers: (layers)" w-layers)
                   ("save-state" "write memory to disk: (save-state)" w-save)))
    (push entry *explore-tools*)
    (unless (assoc (first entry) *tools* :test #'string-equal)
      (push entry *tools*)))
  ;; the core's run-tool calls the function WITHOUT arguments by default — we wrap it
  ;; so that our commands receive the argument string. core.lisp is not modified.
  (let ((orig (and (fboundp 'run-tool) (symbol-function 'run-tool))))
    (setf (symbol-function 'run-tool)
          (lambda (name args)
            (let ((hit (find name *explore-tools* :key #'first :test #'string-equal)))
              (if hit
                  (handler-case (funcall (third hit) args)
                    (error (e) (format t "selection error: ~a~%" e)))
                  (funcall orig name args))))))
  (format t "selection connected: (exam) (fitness) (generation 150) (journal) (rollback N) (layers)~%"))

(connect-selection)
