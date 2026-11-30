;;; eliza2.lisp — контекст + «МАРК решает, как ответить».
;;; Грузится ПОСЛЕ core.lisp, ядро не правит: оборачивает process-message.
;;;
;;; Схема: не «сначала правила», а НАБОР кандидатов от разных источников
;;; (память, продолжение разговора, счётчики, элиза, марков по теме, марков вообще)
;;; и выбор лучшего по очкам. Элиза — один голос из шести, без приоритета.
;;; Шаблонов почти нет: только там, где ответ — факт о самом Марке.

;; ---------- состояние диалога ----------

(defvar *ctx* '()            ; ((вопрос ответ) ...) — новые первыми
  "короткая память диалога")
(defvar *ctx-max* 8)
(defvar *topic-stack* '()    "последние темы, новые первыми")
(defvar *insult-count* 0)
(defvar *praise-count* 0)

(defun ctx-normalize (s) (normalize (or s "")))
(defun ctx-words (s) (words (or s "")))

;; ---------- ругань / похвала ----------

(defparameter *insults*
  '("блять" "бля" "заебал" "заебала" "долбаёб" "долбоёб" "хуй" "нахуй" "пиздец"
    "дурак" "тупой" "идиот" "fuck" "shit" "idiot" "stupid" "dumb"))

(defparameter *praise*
  '("молодец" "круто" "супер" "класс" "огонь" "хорошо" "умница" "топ"
    "nice" "great" "cool" "awesome"))

(defun ctx-insult-p (text)
  (let ((n (ctx-normalize text)))
    (and (some (lambda (w) (search w n)) *insults*) t)))

(defun ctx-praise-p (text)
  (let ((n (ctx-normalize text)))
    (and (some (lambda (w) (search w n)) *praise*) t)))

;; ---------- тема разговора ----------

(defparameter *topic-stop*
  '("потому" "поэтому" "который" "которая" "которые" "вообще" "просто" "тоже" "всё"
    "ещё" "уже" "надо" "можно" "будет" "было" "если" "чтобы" "только" "меня" "тебя"
    "свой" "мою" "твой" "этот" "этой" "такой" "такая" "очень" "right" "about" "there"
    "because" "which" "would" "could" "should" "still" "just" "really"
    "расскажи" "скажи" "покажи" "объясни" "знаешь" "умеешь" "давай" "хочешь"
    "думаешь" "сегодня" "сейчас" "потом" "короче" "слушай" "смотри" "сколько"
    "почему" "зачем" "нельзя" "хватит" "ладно" "понял" "понимаю"
    "говорили" "такое" "помнишь" "помню" "извилина" "извилины")
  "слова, которые не могут быть темой разговора")

(defun ctx-topic ()
  "самое весомое слово последних реплик: длина × свежесть, без стоп-слов и ругани"
  (let ((score (make-hash-table :test #'equal))
        (i 0))
    (dolist (turn *ctx*)
      (let ((w (/ 1.0 (1+ i))))
        (dolist (word (remove-if (lambda (x) (or (< (length x) 4)
                                                (member x *topic-stop* :test #'string=)
                                                (ctx-insult-p x)
                                                (ctx-praise-p x)))
                                 (ctx-words (car turn))))
          (incf (gethash word score 0) (* w (length word)))))
      (incf i))
    (let ((best nil) (bs 0))
      (maphash (lambda (k v) (when (> v bs) (setf best k bs v))) score)
      best)))

(defun ctx-push-topic (topic)
  (when (and topic (plusp (length topic)))
    (unless (equal (first *topic-stack*) topic)
      (push topic *topic-stack*)
      (when (> (length *topic-stack*) 5)
        (setf *topic-stack* (subseq *topic-stack* 0 5))))))

(defun ctx-themes ()
  (if (null (rest *topic-stack*))
      "пока ничего"
      (format nil "~{~a~^ · ~}" (rest *topic-stack*))))

;; ---------- продолжения ----------

(defparameter *follow-markers*
  '("а " "и " "но " "ну " "почему" "зачем" "как так" "и что" "а что" "а он" "а она"
    "а чё" "и чё" "тогда" "а как" "а где" "а кто" "so " "and " "but " "why" "then")
  "с какого слова начинается реплика-продолжение")

(defun ctx-followup-p (text)
  (let* ((n (ctx-normalize text))
         (wc (length (ctx-words n))))
    (and (<= wc 4) (plusp wc)
         (some (lambda (m) (uiop:string-prefix-p m n)) *follow-markers*))))

;; ---------- грубый ствол слова: желейку = желейка ----------

(defparameter *ru-endings*
  '("ами" "ями" "ого" "его" "ому" "ему" "ыми" "ими" "ая" "ое" "ые" "ий" "ый" "ой" "ей"
    "ую" "юю" "ах" "ях" "ом" "ем" "ам" "ям" "ов" "ев" "ы" "и" "а" "я" "у" "ю" "е" "о")
  "окончания, которые режем при сравнении слов")

(defun ctx-stem (w)
  (let ((w (or w "")))
    (if (< (length w) 5)
        w
        (or (loop for e in *ru-endings*
                  when (and (uiop:string-suffix-p w e)
                            (>= (- (length w) (length e)) 4))
                    return (subseq w 0 (- (length w) (length e))))
            w))))

(defun ctx-stems (text) (mapcar #'ctx-stem (ctx-words text)))

;; ---------- выбор языка ответа ----------
;; корпус четырёхъязычный, и марков любит выдать английскую абракадабру
;; на русскую реплику. Поэтому генерим, пока язык не совпадёт.

(defun ctx-gen (seed lang &optional (tries 3))
  "сгенерить фразу в нужном языке. MARKOV_LANG берётся из *lang*, поэтому
подвязываем его под реплику — иначе марков всегда говорит по-английски"
  (let ((*lang* (or lang *lang*)))
    (loop repeat tries
        for g = (improvise (or seed ""))
        when (and g (plusp (length g)) (not (string= g "...")))
          do (when (or (null lang) (eql (text-lang g) lang))
               (return g))
          finally (return nil))))

;; ---------- кандидаты ----------

(defstruct (cand (:constructor cand (source text score)))
  source text score)

(defun ctx-echo-p (q a)
  (let ((nq (ctx-normalize q)) (na (ctx-normalize (or a ""))))
    (or (string= na "") (string= na nq))))

(defun ctx-last-answer () (second (first *ctx*)))

(defun ctx-repeated-p (a)
  (let ((la (ctx-last-answer)))
    (and la (string= (ctx-normalize a) (ctx-normalize la)))))

(defun ctx-text-ok-p (g)
  "марков любит выдать «китайский арабский» — два слова без ничего. такое не ответ"
  (and g (plusp (length g))
       (not (string= g "..."))
       (>= (length (ctx-words g)) 3)
       (>= (length g) 10)))

(defparameter *bad-phrases*
  '("говоришь обо мне" "почему ты так думаешь" "почему ты спрашиваешь"
    "что ты чувствуешь" "расскажи больше про свой")
  "заезженные отражения, которые делают из Марка попугая")

(defun ctx-bad-phrase-p (text)
  (let ((n (ctx-normalize (or text ""))))
    (and (some (lambda (b) (search b n)) *bad-phrases*) t)))

(defun cand-counters (msg)
  "остались только счётчики: они не текст из карточки, а состояние разговора.
остальные заготовленные ответы убраны — Матвей не любит шаблоны."
  (cond
    ((ctx-insult-p msg)
     (incf *insult-count*)
     (cand "count"
           (cond ((= *insult-count* 1) "первый раз прощаю. счёт открыт")
                 ((< *insult-count* 4) (format nil "счёт: ~a" *insult-count*))
                 (t (format nil "~a-й раз за разговор" *insult-count*)))
           75))
    ((ctx-praise-p msg)
     (incf *praise-count*)
     (cand "count" (format nil "спасибо. похвал от тебя: ~a" *praise-count*) 75))))

(defun cand-followup (msg)
  (let ((prev (first *ctx*)))
    (when (and prev (ctx-followup-p msg))
      (let ((hit (recall (concatenate 'string (first prev) " " msg))))
        (when (and hit (not (ctx-echo-p msg (second hit))))
          (cand "followup" (second hit) 95))))))

(defun cand-memory (q)
  "память: сначала точные слова, потом стволы («желейку» находит «желейка»).
Старые догадки (conf < 0.5) не в счёт — они и засоряли ответы."
  (let ((hit (recall q)))
    (when (and hit (not (ctx-echo-p q (second hit))))
      (let* ((overlap (length (intersection (ctx-words q) (ctx-words (first hit))
                                           :test #'string=)))
             ;; conf 0.4 — старая догадка: она может быть права, но не должна
             ;; перебивать то, что нашлось по стволу слова
             (score (if (>= (or (fourth hit) 1.0) 0.5)
                        (+ 100 (* 3 overlap))
                        (+ 55 (* 2 overlap)))))
        (return-from cand-memory (cand "memory" (second hit) score)))))
  (let ((qs (remove-if (lambda (w) (member w *topic-stop* :test #'string=))
                       (ctx-stems q)))
        (best nil) (best-score 0))
    (dolist (entry *memory*)
      (unless (string= (first entry) (second entry))
        (let ((score (length (intersection qs (ctx-stems (first entry)) :test #'string=))))
          (when (and (> score best-score) (not (ctx-echo-p q (second entry))))
            (setf best entry best-score score)))))
    (when (and best (>= best-score 1))
      (cand "memory-stem" (second best) (+ 85 (* 3 best-score))))))

(defun cand-eliza (msg)
  "элиза — один голос из шести; за заезженное и «обо мне» штрафуем"
  (let ((el (eliza-reply msg)))
    (when (and el (not (ctx-echo-p msg el)))
      (let ((score 50))
        (when (ctx-bad-phrase-p el) (decf score 45))
        (when (some (lambda (turn) (string= (ctx-normalize (second turn))
                                            (ctx-normalize el)))
                    (subseq *ctx* 0 (min 3 (length *ctx*))))
          (decf score 40))
        (when (ctx-repeated-p el) (decf score 30))
        (cand "eliza" el score)))))

(defun cand-markov-topic (msg)
  (let* ((topic (ctx-topic))
         (g (and topic (ctx-gen topic (text-lang msg)))))
    (when (and g (ctx-text-ok-p g) (not (ctx-repeated-p g)))
      (let ((score 60))
        (when (and topic (search (ctx-normalize topic) (ctx-normalize g))) (incf score 15))
        ;; «зовут матве» на вопрос про желейку — это просто эхо темы, не ответ
        (when (<= (length (ctx-words g)) 2) (decf score 25))
        (cand "markov-topic" g score)))))

(defun cand-markov (msg)
  (let ((g (ctx-gen "" (text-lang msg))))
    (when (and g (ctx-text-ok-p g) (not (ctx-repeated-p g)))
      (cand "markov" g 30))))

;; ---------- выбор ----------

(defun ctx-think (msg)
  "МАРК думает: собрать кандидатов и взять лучшего. nil — нечего сказать"
  (ctx-push-topic (ctx-topic))
  (let ((cands (remove nil (list (cand-counters msg)
                                 (cand-followup msg)
                                 (cand-memory msg)
                                 (cand-eliza msg)
                                 (cand-markov-topic msg)
                                 (cand-markov msg)))))
    (dolist (c cands)
      (when (ctx-bad-phrase-p (cand-text c))
        (decf (cand-score c) 45)))
    (when cands
      (let ((best (first (sort (copy-list cands) #'> :key #'cand-score))))
        (when (> (cand-score best) 20)
          (cand-text best))))))

;; ---------- показ и обёртка ----------

(defvar *ctx-corpus* nil "кэш corpus.txt — нужен, чтобы сеять маркова словом нужного языка")

(defun ctx-corpus-text ()
  (or *ctx-corpus*
      (setf *ctx-corpus*
            (with-open-file (in "corpus.txt" :if-does-not-exist nil)
              (when in
                (let ((buf (make-string (file-length in))))
                  (subseq buf 0 (read-sequence buf in))))))))

(defun ctx-seed (msg)
  "слово-затравка для маркова: своё из реплики, иначе слово нужного языка из корпуса"
  (let* ((lang (text-lang msg))
         (corpus (or (ctx-corpus-text) ""))
         (own (find-if (lambda (w) (and (> (length w) 2) (search w corpus))) (ctx-words msg))))
    (or own (ctx-topic)
        (loop repeat 20
              for line = (improvise "")     ; марков вернёт фразу из корпуса
              when (and line (eql (text-lang line) lang))
                do (let ((w (first (remove-if (lambda (x) (< (length x) 3)) (ctx-words line)))))
                     (when w (return w)))))))

(defun ctx-say (msg)
  "последняя линия обороны: фраза в языке реплики, потом тема, потом многоточие"
  (or (ctx-think msg)
      (ctx-gen (or (ctx-seed msg) "") (text-lang msg) 4)
      "..."))

(defun ctx-show ()
  (if (null *ctx*)
      (format t "контекст пуст~%")
      (loop for (q a) in (reverse *ctx*) do (format t "  ты: ~a~% марк: ~a~%" q a)))
  (format t "тема: ~a · темы: ~a · грубостей ~a · похвал ~a~%"
          (ctx-topic) (ctx-themes) *insult-count* *praise-count*))

(defvar *core-process-message* (symbol-function 'process-message))

(defun process-message (l &optional (verbose t) (learn t))
  "плоский текст думает ELIZA 2.0 (кандидаты + очки), команды и формы — ядро"
  (let* ((msg (string-trim '(#\Newline #\Space) (or l "")))
         (plain (and (plusp (length msg))
                     (not (eql (char-code (char msg 0)) 40))
                     (not (member (ctx-normalize msg)
                                  '("help" "+" "-" "плюс" "минус" "exit" "stats")
                                  :test #'string=)))))
    (if (not plain)
        (funcall *core-process-message* l verbose learn)
        (let* ((think (ctx-think msg))
               ;; ядро для плоского текста не зовём: память и элизу мы уже учли,
               ;; а его марков печатает сам и обходит наши фильтры
               (ans (or think (ctx-say msg)))
               (ans (if (or (and ans (ctx-echo-p msg ans))
                            (and ans (ctx-bad-phrase-p ans)))
                        (or think (ctx-gen "" (text-lang msg)) "...")
                        ans)))
          (when verbose (format t "~a~%" ans))
          (push (list msg ans) *ctx*)
          (when (> (length *ctx*) *ctx-max*)
            (setf *ctx* (subseq *ctx* 0 *ctx-max*)))
          ans))))

;; инструменты
(push (list "ctx" "show the dialogue context" #'ctx-show) *tools*)
(push (list "topic" "current topic word" (lambda () (or (ctx-topic) "нет темы"))) *tools*)
(push (list "topics" "topic stack" (lambda () (if *topic-stack*
                                                  (format nil "~{~a~^ · ~}" *topic-stack*)
                                                  "стек тем пуст"))) *tools*)

(format t "eliza2: МАРК думает, контекст включён~%")
