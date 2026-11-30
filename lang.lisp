;;; lang.lisp — Mark's language layer: EN / RU / ZH / AR.
;;; The language is DATA, not code: core.lisp only calls (say :key ...).
;;; Project language is English; the UI switches on request:
;;;   (language en|ru|zh|ar)   or   language en   (no parens in chat)
;;; One shared memory (memory.lisp) and one shared corpus (corpus.txt) serve all four
;;; languages. Mark prefers the alphabet of the active language when generating.

(defvar *lang* :en "active UI language (EN by default)")
(defvar *lang-order* '(:en :ru :zh :ar))
(defvar *lang-tables* nil "((:en . plist) (:ru . plist) (:zh . plist) (:ar . plist))")

(defun lang-table (code) (cdr (assoc code *lang-tables*)))

(defun lang-get (key)
  "value of KEY in the active language, falling back to English"
  (or (getf (lang-table *lang*) key)
      (getf (lang-table :en) key)))

(defun lang-name (code) (string-upcase (symbol-name code)))

(defun lang-set (code)
  (if (assoc code *lang-tables*)
      (progn (setf *lang* code) (say :lang-switched (lang-name code)) t)
      (progn (format t "no such language: ~a (en / ru / zh / ar)~%" (or code "")) nil)))

(defun say (key &rest args)
  "print the message for KEY from the active language"
  (let ((tpl (getf (lang-get :msgs) key)))
    (when tpl (format t "~?" tpl args))))

;; stop words of ALL languages: memory is shared, so a Russian question must not be
;; judged by English stop words only
(defun lang-text (key &rest args)
  "the message for KEY as a string (no printing), so core can use it as an answer"
  (let ((tpl (getf (lang-get :msgs) key)))
    (cond ((null tpl) "")
          (args (apply #'format nil tpl args))
          (t tpl))))

(defun lang-stop-all ()
  (let ((out '()))
    (dolist (code *lang-order*)
      (dolist (w (getf (lang-table code) :stop-words))
        (pushnew w out :test #'string=)))
    out))

(defun lang-code (s)
  (let ((a (string-downcase (string-trim " " (or s "")))))
    (cond ((string= a "en") :en)
          ((string= a "ru") :ru)
          ((string= a "zh") :zh)
          ((string= a "ar") :ar)
          (t nil))))

(defun lang-cmd (arg)
  "(language en) / (language ru|zh|ar) / (language) — show current"
  (let ((a (string-trim " " (or arg ""))))
    (cond
      ((string= a "") (say :lang-current (lang-name *lang*)))
      ((lang-code a) (lang-set (lang-code a)))
      (t (format t "usage: (language en|ru|zh|ar)~%")))))

;; help hints: active language first, English as fallback
(defun tool-hint (name)
  (let* ((msgs (lang-get :msgs))
         (en (getf (lang-table :en) :msgs))
         (key (intern (string-upcase name) :keyword)))
    (or (getf (getf msgs :tool-hints) key)
        (getf (getf en :tool-hints) key))))

;; ==================================================================
;; DATA
;; ==================================================================
(setf *lang-tables*
 (list
  ;; ---------------------------------------------------------------- EN
  (cons :en
    (list
     :name "english"
     :stop-words
     '("a" "an" "the" "i" "you" "me" "my" "your" "mine" "yours" "is" "are" "was" "were" "am" "be" "been"
       "to" "of" "in" "on" "at" "for" "and" "or" "but" "do" "does" "did" "it" "this" "that" "these" "those"
       "with" "as" "so" "if" "then" "than" "there" "here" "just" "very" "really" "about" "from" "by"
       "what" "why" "how" "when" "where" "who" "which" "not" "no" "yes" "oh" "well" "like" "know")
     :mirror-pairs
     '(("i" . "you") ("me" . "you") ("my" . "your") ("mine" . "yours")
       ("myself" . "yourself") ("we" . "you") ("our" . "your")
       ("ours" . "yours") ("us" . "you") ("am" . "are"))
     :eliza-rules
     '(("i want" "why do you want ~a?")
       ("i can't" "what stops you from ~a?")
       ("i am afraid" "what are you afraid of — ~a?")
       ("i'm afraid" "what are you afraid of — ~a?")
       ("i hate" "why do you hate ~a?")
       ("i love" "what do you like about ~a?")
       ("i feel" "why do you feel ~a?")
       ("i think" "why do you think ~a?")
       ("me" "tell me more about ~a")
       ("my" "tell me more about your ~a")
       ("always" "can you name one time it was always?")
       ("never" "really never?")
       ("why" "why do you think so?")
       ("everyone" "everyone? who exactly?")
       ("everybody" "everybody? name one")
       ("nobody" "nobody at all?")
       ("you" "why are you talking about me?"))
     :tool-rules
     '(("how much do you know" "stats")
       ("how many do you know" "stats")
       ("stats" "stats")
       ("show memory" "memory")
       ("what do you remember" "memory")
       ("all memory" "memory")
       ("forget" "forget")
       ("generate" "improvise")
       ("invent" "improvise")
       ("improvise" "improvise")
       ("creativity" "creativity")
       ("build a tree" "tree")
       ("create structure" "tree")
       ("make a tree" "tree")
       ("create project" "tree")
       ("clean memory" "dream")
       ("tidy up" "dream")
       ("rules" "rules")
       ("rule registry" "rules")
       ("evolve" "evolve")
       ("goals" "goals")
       ("switch language" "language")
       ("tree" "tree")
       ("sleep" "dream")
       ("what can you do" "help")
       ("help" "help")
       ("tools" "help")
       ("become" "persona")
       ("enable persona" "persona"))
     :msgs
     '(:remembered "noted: ~a => ~a~%"
       :stats "pairs known: ~a (weak: ~a)~%guesses this session: ~a · ratings: ~a 👍 / ~a 👎~%"
       :memory-empty "memory is empty~%"
       :memory-line "~a => ~a~@[ (call ~a)~] [~a]~%"
       :conf-exact "exact"
       :conf-near "almost"
       :conf-guess "guess"
       :recall-miss "i don't remember~%"
       :no-tool "no such tool. !help~%"
       :format-remember "format: !remember question => answer~%"
       :absorbed "absorbed~%"
       :help-head "mark ~a — tools (call them lisp-style: (name ...)):~%"
       :help-foot1 "just talk — mark learns on his own. fix a guess: correct: answer~%"
       :help-foot2 "rate an answer: + (it worked, pin it) or - (it didn't, drop it)~%"
       :help-foot3 "persona: (persona name) to enable, (persona) to show, (persona -) to drop~%"
       :help-foot4 "rules live and die: (rules) who's alive, (evolve) the trial, (revive name) revive~%"
       :lang-switched "language: ~a~%"
       :lang-current "language: ~a~%"
       :dream "dreamt: junk ~a · merged ~a · had ~a, now ~a~%"
       :yes "on"
       :no "off"
       :dont-know "i don't know that yet"
       :banner "mark ~a — i learn on my own. !help — tools. (persona name) — persona. language en|ru|zh|ar — language.~%"
       :tool-hints (:remember "remember a pair: (remember question => answer)"
                    :recall "look up: (recall question)"
                    :improvise "generate a phrase: (improvise [seed])"
                    :absorb "feed text into the corpus"
                    :dream "rebuild memory overnight"
                    :forget "forget a question"
                    :stats "statistics"
                    :memory "show the whole memory"
                    :temp "generation temperature: (temp 1.5)"
                    :creativity "random creativity spikes"
                    :tree "build a file tree (mark-fs)"
                    :goals "agent goals and journal"
                    :agent-clear "erase goals and journal"
                    :macro "define a macro: (macro name (x) \"text {x}\")"
                    :macros "list macros"
                    :run "run a macro"
                    :macro-forget "delete a macro"
                    :macro-learn "learn macros from memory"
                    :code "define a function"
                    :codes "list functions"
                    :code-forget "delete a function"
                    :goal "give the agent a goal"
                    :status "agent status"
                    :log "agent journal"
                    :stop "stop the agent"
                    :persona "enable/show/drop a persona"
                    :persona-define "define a persona"
                    :personas "list personas"
                    :persona-teach "teach the active persona a phrase"
                    :persona-speak "speak as the persona"
                    :rules "who is alive, who died"
                    :evolve "hold the generation trial now"
                    :revive "revive a dead rule"
                    :language "switch language"
                    :help "this help"))))

  ;; ---------------------------------------------------------------- RU
  (cons :ru
    (list
     :name "русский"
     :stop-words
     '("что" "как" "это" "а" "ну" "и" "в" "на" "по" "не" "я" "ты" "он" "она" "они" "мы" "вы" "то" "да" "нет" "у" "о" "же"
       "такой" "такая" "такое" "такие" "сам" "сама" "само" "этот" "эта" "эти" "просто" "вообще" "только" "ещё"
       "если" "бы" "ли" "или" "но" "за" "из" "от" "до" "под" "над" "при" "с" "со" "к" "ко" "об" "про" "без" "для"
       "уже" "вот" "раз" "где" "когда" "почему" "зачем" "какой" "какая" "какие" "чем" "чём" "типа" "короче")
     :mirror-pairs
     '(("я" . "ты") ("меня" . "тебя") ("мне" . "тебе")
       ("мой" . "твой") ("моя" . "твоя") ("моё" . "твоё")
       ("мои" . "твои") ("мы" . "вы") ("нас" . "вас"))
     :eliza-rules
     '(("я хочу" "почему ты хочешь ~a?")
       ("я не могу" "что тебе мешает ~a?")
       ("я боюсь" "чего ты боишься — ~a?")
       ("я ненавижу" "почему ты ненавидишь ~a?")
       ("я люблю" "что тебе нравится в ~a?")
       ("меня" "расскажи больше про ~a")
       ("моя" "расскажи про свою ~a")
       ("мой" "расскажи про свой ~a")
       ("всегда" "можешь привести пример, когда это всегда?")
       ("никогда" "точно ли никогда?")
       ("почему" "почему ты так думаешь?")
       ("все" "все? кто именно?")
       ("никто" "совсем никто?")
       ("ты" "почему ты говоришь обо мне?"))
     :tool-rules
     '(("сколько знаешь" "stats")
       ("статистик" "stats")
       ("покажи память" "memory")
       ("что помнишь" "memory")
       ("вся память" "memory")
       ("забудь" "forget")
       ("сгенерируй" "improvise")
       ("придумай" "improvise")
       ("сочини" "improvise")
       ("креативность" "creativity")
       ("разверни проект" "tree")
       ("создай структуру" "tree")
       ("сделай дерево" "tree")
       ("создай проект" "tree")
       ("построй структуру" "tree")
       ("почисти память" "dream")
       ("приберись" "dream")
       ("поспи" "dream")
       ("умеешь" "help")
       ("что умеешь" "help")
       ("помощь" "help")
       ("инструменты" "help")
       ("стань" "persona")
       ("кем ты" "persona")
       ("включи персону" "persona"))
     :msgs
     '(:remembered "запомнил: ~a => ~a~%"
       :stats "знаю пар: ~a (из них слабых: ~a)~%догадок за сессию: ~a · оценок: ~a 👍 / ~a 👎~%"
       :memory-empty "память пуста~%"
       :memory-line "~a => ~a~@[ (вызов ~a)~] [~a]~%"
       :conf-exact "точно"
       :conf-near "почти"
       :conf-guess "догадка"
       :recall-miss "не помню~%"
       :no-tool "нет такого инструмента. !help~%"
       :format-remember "формат: !remember вопрос => ответ~%"
       :absorbed "впитал~%"
       :help-head "марк ~a — инструменты (вызывай как в лиспе: (имя ...)):~%"
       :help-foot1 "просто болтай — марк сам учится. поправка после догадки: правильно: ответ~%"
       :help-foot2 "оценка ответа: + (сработало, закрепить) или - (не сработало, выбросить)~%"
       :help-foot3 "персона: (persona я) включить, (persona) показать, (persona -) снять~%"
       :help-foot4 "правила живут и умирают: (rules) — кто жив, (evolve) — суд, (revive имя) — вернуть~%"
       :lang-switched "язык: ~a~%"
       :lang-current "язык: ~a~%"
       :dream "🌙 снилось: мусора ~a · слито ~a · было ~a, стало ~a~%"
       :yes "вкл"
       :no "выкл"
       :dont-know "не знаю такого"
       :banner "марк ~a — учусь сам. !help — инструменты. (persona я) — персонаж. language en|ru|zh|ar — язык.~%"
       :tool-hints (:remember "запомнить: (remember вопрос => ответ)"
                    :recall "поиск: (recall вопрос)"
                    :improvise "сгенерить: (improvise [слово])"
                    :absorb "впитать текст: (absorb текст)"
                    :dream "ночная пересборка памяти"
                    :forget "забыть: (forget вопрос)"
                    :stats "статистика"
                    :memory "показать всю память"
                    :temp "температура: (temp 1.5)"
                    :creativity "вспышки креативности"
                    :tree "развернуть файловую структуру (mark-fs)"
                    :goals "цели и журнал агента"
                    :agent-clear "стереть цели и журнал"
                    :macro "создать макрос: (macro имя (x) \"текст {x}\")"
                    :macros "показать макросы"
                    :run "выполнить макрос"
                    :macro-forget "удалить макрос"
                    :macro-learn "обучиться макросам из памяти"
                    :code "определить функцию"
                    :codes "показать функции"
                    :code-forget "удалить функцию"
                    :goal "поставить цель агенту"
                    :status "состояние агента"
                    :log "журнал действий агента"
                    :stop "остановить агента"
                    :persona "включить/показать/снять персону"
                    :persona-define "определить персону"
                    :personas "список персон"
                    :persona-teach "впитать фразу в персону"
                    :persona-speak "сгенерить в духе персоны"
                    :rules "кто жив, кто умер"
                    :evolve "суд поколения"
                    :revive "вернуть мёртвое правило"
                    :language "сменить язык"
                    :help "справка по инструментам"))))

  ;; ---------------------------------------------------------------- ZH
  ;; NOTE: normalize() splits CJK into single characters, so rules are written with
  ;; spaces between characters: "我 想", never "我想".
  (cons :zh
    (list
     :name "中文"
     :stop-words
     '("的" "了" "是" "我" "你" "他" "她" "它" "们" "这" "那" "在" "有" "和" "就" "也" "都" "很" "不" "吗" "呢" "啊"
       "什么" "为什么" "怎么" "但是" "因为" "所以" "一个" "这个" "那个" "还是" "然后" "已经" "可以" "不是")
     :mirror-pairs
     '(("我" . "你") ("你" . "我") ("们" . "们"))
     :eliza-rules
     '(("我 想" "你为什么想 ~a？")
       ("我 不 能" "什么阻止你 ~a？")
       ("我 害怕" "你害怕什么 — ~a？")
       ("我 讨厌" "你为什么讨厌 ~a？")
       ("我 喜欢" "你喜欢 ~a 的什么？")
       ("我 觉得" "你为什么觉得 ~a？")
       ("我 的" "多说一点你的 ~a")
       ("总是" "总是？能举一个例子吗？")
       ("从不" "真的从不吗？")
       ("为什么" "你为什么这样想？")
       ("所有 人" "所有人？到底是谁？")
       ("没 人" "一个人也没有吗？")
       ("你" "你为什么在说我？"))
     :tool-rules
     '(("多少 你 知道" "stats")
       ("统计" "stats")
       ("看 记忆" "memory")
       ("你 记得 什么" "memory")
       ("忘记" "forget")
       ("生成" "improvise")
       ("想象" "improvise")
       ("创造力" "creativity")
       ("建 树" "tree")
       ("创建 结构" "tree")
       ("清理 记忆" "dream")
       ("睡觉" "dream")
       ("你 能 做 什么" "help")
       ("帮助" "help")
       ("工具" "help")
       ("成为" "persona")
       ("角色" "persona"))
     :msgs
     '(:remembered "记住了：~a => ~a~%"
       :stats "已知问答对：~a（其中弱：~a）~%本次猜测：~a · 评价：~a 👍 / ~a 👎~%"
       :memory-empty "记忆是空的~%"
       :memory-line "~a => ~a~@[（调用 ~a）~] [~a]~%"
       :conf-exact "准确"
       :conf-near "差不多"
       :conf-guess "猜测"
       :recall-miss "我不记得~%"
       :no-tool "没有这个工具。!help~%"
       :format-remember "格式：!remember 问题 => 答案~%"
       :absorbed "吸收了~%"
       :help-head "马克 ~a — 工具（像 lisp 一样调用：(名字 ...)）：~%"
       :help-foot1 "随便聊 — 马克自己学习。修正猜测：correct: 答案~%"
       :help-foot2 "评价回答：+ 有用，- 没用~%"
       :help-foot3 "角色：(persona 名字) 开启，(persona) 查看，(persona -) 关闭~%"
       :help-foot4 "规则会生会死：(rules) 谁活着，(evolve) 审判，(revive 名字) 复活~%"
       :lang-switched "语言：~a~%"
       :lang-current "语言：~a~%"
       :dream "梦见了：垃圾 ~a · 合并 ~a · 原来 ~a，现在 ~a~%"
       :yes "开"
       :no "关"
       :dont-know "我还不知道这个"
       :banner "马克 ~a — 我自己学习。!help — 工具。(persona 名字) — 角色。language en|ru|zh|ar — 语言。~%")))

  ;; ---------------------------------------------------------------- AR
  (cons :ar
    (list
     :name "العربية"
     :stop-words
     '("من" "في" "على" "إلى" "عن" "مع" "أن" "إن" "لا" "ما" "هذا" "هذه" "هو" "هي" "أنا" "أنت" "نحن" "هم"
       "كان" "قد" "لقد" "ثم" "أو" "و" "لكن" "إذا" "حتى" "كل" "بعض" "كيف" "لماذا" "ماذا" "هل" "يا")
     :mirror-pairs
     '(("أنا" . "أنت") ("أنت" . "أنا") ("لي" . "لك")
       ("نحن" . "أنتم") ("هم" . "أنتم"))
     :eliza-rules
     '(("أريد" "لماذا تريد ~a؟")
       ("لا أستطيع" "ما الذي يمنعك من ~a؟")
       ("أخاف" "من ماذا تخاف — ~a؟")
       ("أكره" "لماذا تكره ~a؟")
       ("أحب" "ما الذي يعجبك في ~a؟")
       ("أشعر" "لماذا تشعر ~a؟")
       ("أعتقد" "لماذا تعتقد ~a؟")
       ("دائما" "هل يمكنك إعطاء مثال؟")
       ("أبدا" "حقا أبدا؟")
       ("لماذا" "لماذا تعتقد ذلك؟")
       ("الجميع" "الجميع؟ من بالتحديد؟")
       ("لا أحد" "لا أحد على الإطلاق؟")
       ("أنت" "لماذا تتحدث عني؟"))
     :tool-rules
     '(("كم تعرف" "stats")
       ("إحصائيات" "stats")
       ("أظهر الذاكرة" "memory")
       ("ماذا تتذكر" "memory")
       ("انس" "forget")
       ("أنشئ" "improvise")
       ("تخيل" "improvise")
       ("إبداع" "creativity")
       ("ابني شجرة" "tree")
       ("أنشئ هيكل" "tree")
       ("نظف الذاكرة" "dream")
       ("نم" "dream")
       ("ماذا تستطيع" "help")
       ("مساعدة" "help")
       ("أدوات" "help")
       ("كن" "persona")
       ("شخصية" "persona"))
     :msgs
     '(:remembered "حفظت: ~a => ~a~%"
       :stats "الأزواج المعروفة: ~a (الضعيفة: ~a)~%التخمينات: ~a · التقييمات: ~a 👍 / ~a 👎~%"
       :memory-empty "الذاكرة فارغة~%"
       :memory-line "~a => ~a~@[ (استدعاء ~a)~] [~a]~%"
       :conf-exact "دقيق"
       :conf-near "تقريبا"
       :conf-guess "تخمين"
       :recall-miss "لا أتذكر~%"
       :no-tool "لا توجد أداة كهذه. !help~%"
       :format-remember "الصيغة: !remember سؤال => جواب~%"
       :absorbed "امتصصت~%"
       :help-head "مارك ~a — الأدوات (استدعها كما في lisp: (الاسم ...)):~%"
       :help-foot1 "تحدث فقط — مارك يتعلم بنفسه. صحح تخمينا: правильно: جواب~%"
       :help-foot2 "قيّم الجواب: + نجح، - لم ينجح~%"
       :help-foot3 "شخصية: (persona الاسم) لتشغيلها، (persona) لعرضها، (persona -) لإيقافها~%"
       :help-foot4 "القواعد تحيا وتموت: (rules) من حي، (evolve) المحاكمة، (revive الاسم) إحياء~%"
       :lang-switched "اللغة: ~a~%"
       :lang-current "اللغة: ~a~%"
       :dream "حلمت: مهملات ~a · دمج ~a · كان ~a، صار ~a~%"
       :yes "تشغيل"
       :no "إيقاف"
       :dont-know "لا أعرف هذا بعد"
       :banner "مارك ~a — أتعلم بنفسي. !help — الأدوات. (persona الاسم) — شخصية. language en|ru|zh|ar — اللغة.~%")))))

;; CJK rules must match normalize() output, which has ONE space between every
;; ideograph. Rewrite ZH keys once at load time instead of hand-padding them.
(defun cjk-spaceify (s)
  (format nil "~{~a~^ ~}" (remove #\Space (coerce s 'list))))

(dolist (tbl *lang-tables*)
  (when (eq (car tbl) :zh)
    (let ((p (cdr tbl)))
      (setf (getf p :eliza-rules)
            (mapcar (lambda (r) (list (cjk-spaceify (first r)) (second r)))
                    (getf p :eliza-rules)))
      (setf (getf p :tool-rules)
            (mapcar (lambda (r) (list (cjk-spaceify (first r)) (second r)))
                    (getf p :tool-rules))))))
