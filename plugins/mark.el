;;; mark.el --- talk to MARK (selflearner) straight from Emacs -*- lexical-binding: t; -*-

;;; Commentary:

;; Needs a running ~/selflearner/web/server.py (localhost:8000 by default).
;;
;;   M-x mark-ask          -- ask a question, the answer is inserted at point
;;   M-x mark-ask-region   -- ask about the selected text
;;   M-x mark-reply        -- show the answer in the *mark* buffer (long replies)
;;   M-x mark-train        -- teach: question + answer
;;   M-x mark-train-region -- teach: the selection is the answer, ask for the question
;;
;; The plugin is a client only: it never starts its own SBCL, otherwise two
;; processes would overwrite each other's memory.lisp. One process, many clients.

;;; Code:

(require 'json)
(require 'url)

(defgroup mark nil
  "Integration with the MARK agent."
  :group 'tools)

(defcustom mark-url "http://localhost:8000/chat"
  "MARK chat endpoint URL."
  :type 'string
  :group 'mark)

(defcustom mark-timeout 15
  "Seconds to wait for a reply."
  :type 'integer
  :group 'mark)

(defcustom mark-learn-url "http://localhost:8000/learn"
  "MARK learning endpoint URL."
  :type 'string
  :group 'mark)

(defun mark--post (msg)
  "Send MSG to MARK. Return the reply string or nil."
  (let* ((url-request-method "POST")
         (url-request-extra-headers '(("Content-Type" . "application/json")))
         (url-request-data (encode-coding-string
                            (json-encode `(("msg" . ,msg)))
                            'utf-8))
         (buf (condition-case err
                  (url-retrieve-synchronously mark-url t t mark-timeout)
                (error
                 (message "MARK is down: %s -- start ~/selflearner/web/server.py"
                          (error-message-string err))
                 nil))))
    (when (buffer-live-p buf)
      (unwind-protect
          (with-current-buffer buf
            (goto-char (point-min))
            (if (not (re-search-forward "^$" nil t))
                (progn (message "MARK: empty reply") nil)
              (let* ((raw (buffer-substring-no-properties (point) (point-max)))
                     (body (decode-coding-string
                            (if (multibyte-string-p raw)
                                (encode-coding-string raw 'utf-8)
                              raw)
                            'utf-8)))
                (cdr (assoc 'reply (json-read-from-string body))))))
        (kill-buffer buf)))))

(defun mark-ask (question)
  "Ask MARK and insert the answer at point."
  (interactive "sAsk MARK: ")
  (let ((reply (mark--post question)))
    (unless reply (user-error "MARK did not reply"))
    (insert reply)))

(defun mark--learn (q a)
  "Teach MARK the pair Q -> A. Return t on success, nil on failure."
  (let* ((url-request-method "POST")
         (url-request-extra-headers '(("Content-Type" . "application/json")))
         (url-request-data (encode-coding-string
                            (json-encode `(("q" . ,q) ("a" . ,a)))
                            'utf-8))
         (buf (condition-case err
                  (url-retrieve-synchronously mark-learn-url t t mark-timeout)
                (error
                 (message "MARK is down: %s -- start ~/selflearner/web/server.py"
                          (error-message-string err))
                 nil))))
    (when (buffer-live-p buf)
      (unwind-protect
          (with-current-buffer buf
            (goto-char (point-min))
            (if (not (re-search-forward "^$" nil t))
                nil
              (let* ((raw (buffer-substring-no-properties (point) (point-max)))
                     (body (decode-coding-string
                            (if (multibyte-string-p raw)
                                (encode-coding-string raw 'utf-8)
                              raw)
                            'utf-8)))
                (eq (cdr (assoc 'ok (json-read-from-string body))) t))))
        (kill-buffer buf)))))

(defun mark-train (question answer)
  "Teach MARK to answer ANSWER to QUESTION."
  (interactive "sQuestion: \nsAnswer: ")
  (if (mark--learn question answer)
      (message "MARK remembered: %s -> %s" question answer)
    (user-error "MARK did not remember it (check the server and the log at %s)"
                mark-learn-url)))

(defun mark-train-region (beg end)
  "Teach MARK that the selected text is the answer; ask for the question."
  (interactive "r")
  (let ((answer (buffer-substring-no-properties beg end))
        (question (read-string "Which question does this answer: ")))
    (deactivate-mark)
    (if (mark--learn question answer)
        (message "MARK remembered: %s" question)
      (user-error "MARK did not remember it (check the server and the log at %s)"
                  mark-learn-url))))

(defun mark-ask-region (beg end)
  "Ask MARK about the selected text."
  (interactive "r")
  (let* ((text (buffer-substring-no-properties beg end))
         (q (read-string "What to ask about the selection: ")))
    (let ((reply (mark--post (format "%s\n\n---\n%s" q text))))
      (unless reply (user-error "MARK did not reply"))
      (deactivate-mark)
      (insert "\n" reply "\n"))))

(defun mark-reply (question)
  "Ask MARK and show the answer in the *mark* buffer."
  (interactive "sAsk MARK: ")
  (let ((reply (mark--post question)))
    (unless reply (user-error "MARK did not reply"))
    (with-current-buffer (get-buffer-create "*mark*")
      (let ((inhibit-read-only t))
        (erase-buffer)
        (insert question "\n\n" reply))
      (special-mode)
      (display-buffer (current-buffer)))))

(provide 'mark)
;;; mark.el ends here
