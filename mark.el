;;; mark.el --- МАРК в Emacs: мост к sbcl-ядру и ответы в telega -*- lexical-binding: t -*-
;;
;; МАРК — не нейросеть: память пар + марков по корпусу. Живёт он в SBCL,
;; поэтому Emacs держит с ним один долгий процесс (api-brain.lisp) и меняется
;; строчками: вопрос -> ровно одна строка ответа.
;;
;; Что умеет:
;;   1) M-x mark-ask            — спросить в минибуфере
;;   2) M-x mark-chat           — буфер как чат (RET отправляет, ответ печатается)
;;   3) telega: если чат в `mark-telega-chats`, МАРК сам отвечает на входящее
;;
;; Загрузка: (load "~/selflearner/mark.el")  — или из init.el.
;; ВНИМАНИЕ: телега-часть включается только для чатов из белого списка.
;; МАРК НИКОГДА не отвечает людям, которых ты не вписал руками.

;;; Code:

(defgroup mark nil "МАРК: свой лисп-агент." :group 'applications)

(defcustom mark-dir (expand-file-name "~/selflearner")
  "Каталог МАРКа (там api-brain.lisp и corpus.txt)."
  :type 'directory)

(defcustom mark-sbcl "sbcl"
  "Исполняемый файл SBCL."
  :type 'string)

(defcustom mark-answer-timeout 25
  "Сколько секунд ждать ответа."
  :type 'number)

(defcustom mark-telega-chats nil
  "Заголовки чатов telega, где МАРК отвечает сам.
Пустой список = телега-интеграция выключена (по умолчанию)."
  :type '(repeat string))

(defvar mark--proc nil)
(defvar mark--buf nil)
(defvar mark--stderr-buf nil)
(defvar mark--sending nil
  "t, пока мы сами отправляем сообщение — чтобы не ответить на свой же ответ.")

;; ---------- процесс ----------

(defun mark-running-p ()
  (and mark--proc (process-live-p mark--proc)))

(defun mark--read-line (&optional timeout)
  "Прочитать одну строку из stdout МАРКа."
  (let* ((deadline (time-add nil (seconds-to-time (or timeout mark-answer-timeout))))
         (line nil))
    (while (and (not line) (mark-running-p)
                (time-less-p (current-time) deadline))
      (accept-process-output mark--proc 0.05)
      (with-current-buffer mark--buf
        (save-excursion
          (goto-char (point-min))
          (when (search-forward "\n" nil t)
            (setq line (buffer-substring-no-properties (point-min) (1- (point))))
            (delete-region (point-min) (point))))))
    (when (and (null line) (mark-running-p))
      (message "марк: молчит дольше %sс" (or timeout mark-answer-timeout)))
    line))

(defun mark--unescape (s)
  (when s
    (replace-regexp-in-string "\\\\n" "\n" (replace-regexp-in-string "\\\\t" "\t" s))))

;;;###autoload
(defun mark-start ()
  "Поднять процесс МАРКа (если он ещё не поднят)."
  (interactive)
  (unless (mark-running-p)
    (setq mark--buf (get-buffer-create " *mark*")
          mark--stderr-buf (get-buffer-create " *mark-stderr*"))
    (with-current-buffer mark--buf (erase-buffer))
    (with-current-buffer mark--stderr-buf (erase-buffer))
    (setq mark--proc
          (make-process
           :name "mark"
           :buffer mark--buf
           :stderr mark--stderr-buf
           :command (list mark-sbcl "--script" (expand-file-name "api-brain.lisp" mark-dir))
           :coding 'utf-8-unix
           :noquery t))
    ;; при загрузке ядро печатает свои баннеры, последний — READY
    (let ((line nil) (n 0))
      (while (and (< n 20) (not (equal line "READY")))
        (setq line (mark--read-line 30) n (1+ n)))
      (message "марк: %s" (if (equal line "READY")
                              "на связи"
                            (format "не дождался READY (последнее: %s)" line))))))

(defun mark-stop ()
  "Погасить процесс МАРКа."
  (interactive)
  (when (mark-running-p)
    (with-current-buffer mark--buf (erase-buffer))
    (process-send-string mark--proc "exit\n")
    (accept-process-output mark--proc 1)
    (when (mark-running-p) (delete-process mark--proc)))
  (setq mark--proc nil)
  (message "марк: выключен"))

;;;###autoload
(defun mark-ask (text)
  "Спросить МАРКа и вернуть строку ответа (или nil)."
  (interactive (list (read-string "ты: ")))
  (mark-start)
  (with-current-buffer mark--buf (erase-buffer))
  (process-send-string mark--proc (concat text "\n"))
  (mark--unescape (mark--read-line)))

;;;###autoload
(defun mark-say (text)
  "Отправить МАРКу реплику без печати (на случай, если нужно тихо)."
  (mark-start)
  (process-send-string mark--proc (concat text "\n")))

;; ---------- чат-буфер ----------

(defvar mark-chat-mode-map
  (let ((map (make-sparse-keymap)))
    (define-key map (kbd "RET") #'mark-chat-send-at-point)
    map))

(define-derived-mode mark-chat-mode fundamental-mode "МАРК"
  "Чат с МАРКом: пиши и жми RET."
  (setq-local mark-chat-mode-map mark-chat-mode-map))

(defun mark-chat-send-at-point ()
  "Отправить строку под курсором МАРКу и напечатать ответ."
  (interactive)
  (let* ((beg (line-beginning-position))
         (end (line-end-position))
         (text (string-trim (buffer-substring-no-properties beg end))))
    (if (string-empty-p text)
        (insert "\n")
      (goto-char end)
      (insert "\n")
      (let ((ans (mark-ask text)))
        (insert (format "марк: %s\n\n" (or ans "<молчит>")))))))

;;;###autoload
(defun mark-chat ()
  "Открыть буфер-чат с МАРКом."
  (interactive)
  (let ((buf (get-buffer-create "*МАРК*")))
    (with-current-buffer buf
      (unless (derived-mode-p 'mark-chat-mode)
        (mark-chat-mode)
        (insert "марк: на связи. пиши, RET отправляет.\n\n"))
      (goto-char (point-max)))
    (pop-to-buffer buf)))

;; ---------- telega ----------

(defun mark-telega--interesting-p (chat)
  (and mark-telega-chats
       (member (telega-chat-title chat) mark-telega-chats)))

(defun mark--strip-self (text)
  "Убрать с конца уже напечатанный ответ, чтобы не ответить самому себе."
  (string-trim (or text "")))

(defun mark-telega-maybe-reply (msg)
  "Ответить в чате, если он в белом списке и сообщение текстовое."
  (when (and (bound-and-true-p telega-version)
             (not mark--sending)
             (fboundp 'telega-msg-chat)
             (telega-msg-chat msg))
    (let* ((chat (telega-msg-chat msg))
           (text (mark--strip-self (telega-msg-content-text msg))))
      (when (and (mark-telega--interesting-p chat)
                 (not (string-empty-p text))
                 ;; не отвечаем на то, что уже похоже на наш ответ
                 (not (string-prefix-p "марк:" text)))
        (let ((ans (mark-ask text)))
          (when (and ans (not (string-empty-p ans)))
            (let ((mark--sending t))
              (telega--sendMessage
               chat
               (list :@type "inputMessageText"
                     :text (list :@type "formattedText"
                                 :text ans
                                 :entities []))))))))))

(defun mark-telega-enable (&rest chats)
  "Включить автоответы МАРКа для перечисленных чатов (по заголовку)."
  (interactive)
  (setq mark-telega-chats chats)
  (add-hook 'telega-chat-post-message-hook #'mark-telega-maybe-reply)
  (message "марк: автоответ в %s" (if chats (string-join chats ", ") "нигде")))

(defun mark-telega-disable ()
  "Выключить автоответы МАРКа в телеге."
  (interactive)
  (remove-hook 'telega-chat-post-message-hook #'mark-telega-maybe-reply)
  (message "марк: в телеге молчит"))

(provide 'mark)
;;; mark.el ends here
