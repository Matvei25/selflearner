;;;; lynx.lisp — глаза МАРКа: читает страницы текстовым браузером lynx
;;;; грузится ПОСЛЕ core.lisp, сам core не правит.
;;;;
;;;;   (lynx <url>)   — прочитать страницу и показать начало
;;;;   (study <url>)  — прочитать, запомнить пару «что там на <хост>» и залить текст в корпус
;;;;
;;;; пример: (study https://example.com)

(defparameter *lynx-width* 100)
(defparameter *lynx-preview* 24)
(defparameter *lynx-cap* 20000)     ; сколько символов максимум забирать в корпус

(defun lynx-clean (text)
  "убрать CR, схлопнуть пустые строки, срезать хвостовые пробелы"
  (let* ((no-cr (substitute #\Space #\Return text))
         (lines (uiop:split-string no-cr :separator '(#\Newline)))
         (trimmed (mapcar (lambda (l) (string-right-trim " " l)) lines))
         (out '())
         (blank 0))
    (dolist (l trimmed)
      (if (uiop:emptyp (string-trim " " l))
          (progn (incf blank)
                 (when (= blank 1) (push "" out)))
          (progn (setf blank 0) (push l out))))
    (format nil "~{~a~%~}" (nreverse out))))

(defun lynx-dump (url)
  "сырой текст страницы через lynx -dump. nil, если не вышло"
  (handler-case
      (let ((out (uiop:run-program
                  (list "lynx" "-dump" "-nolist"
                        "-width" (format nil "~d" *lynx-width*)
                        "-connect_timeout=10" "-read_timeout=25"
                        url)
                  :output :string :error-output nil :ignore-error-status t)))
        (let ((clean (lynx-clean out)))
          (if (uiop:emptyp (string-trim " " clean)) nil clean)))
    (error (e) (declare (ignore e)) nil)))

(defun lynx-url (s)
  "нормализовать адрес: убрать кавычки, добавить схему, если её нет.
   ВАЖНО: в чате МАРКа писать URL без \"://\" — иначе ридер лиспа принимает
   https за имя пакета и форма молча умирает. (study example.com) работает."
  (let ((u (string-trim " \"" s)))
    (cond ((uiop:emptyp u) "")
          ((search "://" u) u)
          (t (concatenate 'string "https://" u)))))

(defun lynx-host (url)
  (let* ((p (search "://" url))
         (start (if p (+ p 3) 0))
         (rest (subseq url start))
         (slash (position #\/ rest)))
    (if slash (subseq rest 0 slash) rest)))

(defun lynx-squash (s)
  "убрать переводы строк и лишние пробелы — для короткой подписи"
  (string-trim " " (substitute #\Space #\Newline s)))

(defun lynx-read (url)
  "прочитать страницу и показать первые строки"
  (let ((url (lynx-url url)))
    (if (uiop:emptyp url)
        (format t "нужен адрес: (lynx https://example.com)~%")
        (let ((text (lynx-dump url)))
          (if (null text)
              (format t "не открылось: ~a~%" url)
              (let* ((lines (remove "" (uiop:split-string
                                        (string-right-trim '(#\Newline) text)
                                        :separator '(#\Newline))))
                     (head (if (> (length lines) *lynx-preview*)
                               (subseq lines 0 *lynx-preview*)
                               lines)))
                (format t "~%=== ~a (~d строк прочитано) ===~%" (lynx-host url) (length lines))
                (dolist (l head) (format t "~a~%" l))
                (when (> (length lines) (length head))
                  (format t "...~%"))
                (format t "~%")))))))

(defun lynx-study (url)
  "прочитать страницу, запомнить и залить в корпус"
  (let ((url (lynx-url url)))
    (if (uiop:emptyp url)
        (format t "нужен адрес: (study https://example.com)~%")
        (let ((text (lynx-dump url)))
          (if (null text)
              (format t "не открылось: ~a~%" url)
              (let* ((host (lynx-host url))
                     (body (subseq text 0 (min (length text) *lynx-cap*)))
                     (lines (remove "" (uiop:split-string
                                        (string-right-trim '(#\Newline) body)
                                        :separator '(#\Newline))))
                     (summary (lynx-squash
                               (format nil "~{~a ~}"
                                       (subseq lines 0 (min 6 (length lines)))))))
                (absorb body)                       ; словарь/стиль — в корпус
                (remember (format nil "что там на ~a" host)
                          (subseq summary 0 (min (length summary) 220))
                          0.9 nil)                  ; пара — в память
                (format t "прочитал ~a: ~d символов, ~d строк~%" host (length body) (length lines))
                (format t "запомнил: ~a~%" (subseq summary 0 (min (length summary) 160)))))))))


(defun lynx-link-list (url)
  "все ссылки страницы: список (номер . абсолютный-адрес).
   lynx сам разворачивает относительные ссылки в абсолютные."
  (handler-case
      (let ((out (uiop:run-program
                  (list "lynx" "-dump" "-listonly" "-width" "100"
                        "-connect_timeout=10" "-read_timeout=25" url)
                  :output :string :error-output nil :ignore-error-status t))
            (links '()))
        (dolist (line (uiop:split-string out :separator '(#\Newline)))
          (let* ((l (string-left-trim " " (substitute #\Space #\Return line)))
                 (dot (position #\. l)))
            (when (and dot (plusp dot))
              (let ((num (ignore-errors (parse-integer (subseq l 0 dot) :junk-allowed t)))
                    (rest (string-left-trim " " (subseq l (1+ dot)))))
                (when (and num (not (uiop:emptyp rest)) (search "://" rest))
                  (push (cons num (first (uiop:split-string rest :separator '(#\Space))))
                        links))))))
        (nreverse links))
    (error (e) (declare (ignore e)) nil)))

(defun lynx-links (url)
  "показать ссылки страницы — то, по чему можно «кликнуть»"
  (let* ((u (lynx-url url))
         (links (lynx-link-list u)))
    (if (null links)
        (format t "ссылок не нашёл на ~a~%" u)
        (progn
          (format t "~%=== ~a: ~d ссылок ===~%" (lynx-host u) (length links))
          (dolist (l (if (> (length links) 25) (subseq links 0 25) links))
            (format t "~2d. ~a~%" (car l) (cdr l)))
          (when (> (length links) 25) (format t "...~%"))
          (format t "~%")))))

(defun lynx-click (url n)
  "«кликнуть» по ссылке номер N — то есть открыть её"
  (let* ((u (lynx-url url))
         (n (ignore-errors (parse-integer (string-trim " " n)))))
    (if (null n)
        (format t "нужен номер ссылки: (click example.com 3)~%")
        (let* ((links (lynx-link-list u))
               (hit (assoc n links)))
          (if (null hit)
              (format t "на ~a нет ссылки номер ~d (есть 1..~d)~%"
                      (lynx-host u) n (length links))
              (progn
                (format t "кликаю ~d: ~a~%" n (cdr hit))
                (lynx-read (cdr hit))
                (cdr hit)))))))


;;; --- автономный обход: МАРК сам выбирает ссылку и запоминает прочитанное ---

(defparameter *web-seed* "https://text.npr.org")
(defparameter *web-steps* 6)
(defparameter *web-visited* (make-hash-table :test 'equal))
(defparameter *web-log* '())
(defparameter *web-stop* nil)
(defparameter *web-host* "")

(defun web-words (s)
  "слова из адреса: слаг, дефисы/подчёркивания как разделители"
  (let ((acc '()) (cur ""))
    (labels ((flush ()
               (when (> (length cur) 2) (push (string-downcase cur) acc))
               (setf cur "")))
      (loop for ch across (string-downcase s) do
        (if (or (alpha-char-p ch) (digit-char-p ch))
            (setf cur (concatenate 'string cur (string ch)))
            (flush)))
      (flush))
    (nreverse acc)))

(defun web-colon-path-p (url)
  "двоеточие в пути — почти всегда служебное пространство имён (Special:, Posebno:, Файл:)"
  (let* ((p (search "://" url))
         (rest (if p (subseq url (+ p 3)) url))
         (slash (position #\/ rest)))
    (and slash (position #\: (subseq rest slash)))))

(defun web-boring-p (url)
  "мусорные ссылки: картинки, правки, спецстраницы, якоря"
  (let ((u (string-downcase url)))
    (when (web-colon-path-p u) (return-from web-boring-p t))
    (or (search ".png" u) (search ".jpg" u) (search ".jpeg" u) (search ".svg" u)
        (search ".gif" u) (search ".pdf" u) (search ".zip" u) (search ".css" u)
        (search "action=edit" u) (search "special:" u) (search "wikipedia:contact" u)
        (search "javascript:" u) (search "mailto:" u) (search "?printable" u)
        (search "/login" u) (search "/signin" u)
        (search "index.php?title=" u) (search "%3a" u) (search "?returnto=" u)
        (search "special" u) (search "i%cc%81" u)
        (search "служеб" u) (search "спеціаль" u) (search "специаль" u)
        (search "donate." u) (search "&wmf_" u) (search "регистрац" u)
        (search "registr" u) (search "/w/index.php" u))))


(defun web-interest (url)
  "насколько ссылка «знакома»: сколько её слов уже встречалось в памяти.
   это и есть тяга: марк идёт туда, где узнаёт слова, а не в случайную дыру."
  (let ((score 0)
        (sample (if (> (length *memory*) 300) (subseq *memory* 0 300) *memory*)))
    (dolist (w (web-words url))
      (when (some (lambda (entry)
                    (member w (web-words (format nil "~a" (first entry))) :test #'string=))
                  sample)
        (incf score)))
    score))

(defun web-pick (links)
  "выбрать ссылку: максимум знакомости + немного шума, чтобы не зациклиться"
  (let ((best nil) (best-score -1))
    (dolist (l links)
      (let* ((url (cdr l))
             (score (+ (web-interest url)
                       (if (and (not (uiop:emptyp *web-host*)) (search *web-host* url)) 1.5 0)
                       (/ (random 100) 100.0))))
        (when (and (not (search "#" url))
                   (not (gethash url *web-visited*))
                   (not (web-boring-p url))
                   (> score best-score))
          (setf best url best-score score))))
    best))


(defun web-summary (text)
  "первая содержательная строка: не меню, не якорь, не заголовок списка"
  (let ((best ""))
    (dolist (l (uiop:split-string text :separator '(#\Newline)))
      (let ((s (string-trim " " (substitute #\Space #\Return l))))
        (when (and (uiop:emptyp best)
                   (>= (length s) 60)
                   (not (member (char s 0) '(#\# #\[ #\* #\- #\| #\+)))
                   (not (search "Wikipedia (" s))
                   (not (search "Jump to content" s))
                   (not (search "Перейти до вмісту" s)))
          (setf best s))))
    (if (uiop:emptyp best) (subseq text 0 (min 120 (length text))) best)))

(defun browse (&optional (steps *web-steps*))
  "автономный обход: от *web-seed* по одной ссылке за шаг, всё в память и корпус"
  (let ((steps (or (ignore-errors (parse-integer (string-trim " " (format nil "~a" steps))))
                   *web-steps*))
        (url *web-seed*)
        (done 0))
    (setf *web-stop* nil)
    (format t "~%=== автономный обход: ~d шагов, старт ~a ===~%" steps url)
    (dotimes (i steps)
      (when *web-stop* (format t "остановлен~%") (return))
      (setf (gethash url *web-visited*) t)
      (let ((text (lynx-dump url)))
        (cond
          ((null text) (format t "~d. ~a — не открылось~%" (1+ i) url))
          (t
           (let* ((host (lynx-host url))
                  (lines (remove "" (uiop:split-string
                                     (string-right-trim '(#\Newline) text)
                                     :separator '(#\Newline))))
                  (summary (web-summary text))
                  (links (remove-if (lambda (l) (gethash (cdr l) *web-visited*))
                                    (lynx-link-list url)))
                  (next (web-pick links)))
             (setf *web-host* host)
             (absorb (subseq text 0 (min (length text) *lynx-cap*)))
             (remember (format nil "что там на ~a" (subseq url 0 (min (length url) 120)))
                       (subseq summary 0 (min (length summary) 200)) 0.9 nil)
             (push (list url host (length links)) *web-log*)
             (incf done)
             (format t "~d. ~a — ~d символов, ~d ссылок~%" (1+ i) host (length text) (length links))
             (format t "   запомнил: ~a~%" (subseq summary 0 (min (length summary) 110)))
             (if next
                 (progn (format t "   иду дальше: ~a~%" next) (setf url next))
                 (progn (format t "   тупик, возвращаюсь на старт~%") (setf url *web-seed*))))))))
    (format t "=== шагов сделано: ~d, страниц в памяти обхода: ~d ===~%" done (length *web-log*))
    done))

(defun web-stop () (setf *web-stop* t) (format t "остановлюсь после текущей страницы~%"))
(defun web-log () (format t "~%=== журнал обхода ===~%")
  (dolist (r (reverse *web-log*)) (format t "~a — ~d ссылок~%" (second r) (third r)))
  (format t "~%"))

;;; --- регистрация в чате МАРКа ---
;; run-tool по умолчанию зовёт функцию без аргументов, поэтому подменяем его
;; обёрткой: свои имена — с аргументом, остальное — как было.

(push (list "lynx" "read a page: (lynx example.com)" 'lynx-read) *tools*)
(push (list "study" "read and memorize a page: (study example.com)" 'lynx-study) *tools*)
(push (list "links" "links on a page: (links example.com)" 'lynx-links) *tools*)
(push (list "click" "follow a link: (click example.com 3)" 'lynx-click) *tools*)
(push (list "browse" "autonomous web walk: (browse [steps])" 'browse) *tools*)
(push (list "web-log" "walk journal: (web-log)" 'web-log) *tools*)
(push (list "web-stop" "stop the walk" 'web-stop) *tools*)

(unless (fboundp 'run-tool-original)
  (setf (symbol-function 'run-tool-original) (symbol-function 'run-tool))
  (setf (symbol-function 'run-tool)
        (lambda (name args)
          (cond ((string-equal name "lynx") (lynx-read args))
                ((string-equal name "study") (lynx-study args))
                ((string-equal name "links") (lynx-links args))
                ((string-equal name "browse") (browse args))
                ((string-equal name "web-log") (web-log))
                ((string-equal name "web-stop") (web-stop))
                ((string-equal name "click")
                 (let* ((sp (position #\Space args))
                        (page (if sp (subseq args 0 sp) args))
                        (num (if sp (subseq args (1+ sp)) "")))
                   (lynx-click page num)))
                (t (run-tool-original name args))))))

(format t "lynx module: (lynx <адрес>) читать, (study <адрес>) запомнить, (links <адрес>) ссылки, (click <адрес> N) перейти~%")
