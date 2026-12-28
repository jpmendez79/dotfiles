(add-to-list 'load-path "~/.emacs.d/lisp")
(setq gnus-o365-oauth2-tenant-id "2d4dad3f-50ae-47d9-83a0-9ae2b1f466f8")
(setq gnus-o365-oauth2-client-id "9e5f94bc-e8a4-4e73-b8be-63364c29d753")
(setq gnus-o365-oauth2-client-secret nil)
(setq gnus-o365-oauth2-redirect-uri "https://localhost")

(require 'nnimap)
(require 'oauth2)
(require 'gnus-o365-oauth2)

;; Must come AFTER the require, because the file sets it with defconst
(setq gnus-o365-resource-url
      "offline_access https://outlook.office.com/IMAP.AccessAsUser.All")

(defun my-o365-imap-login (user _password)
  "Log in to Office 365 with XOAUTH2, for the LSU account only."
  (when (and (string= user "jmend46@lsu.edu")
             (nnimap-capability "AUTH=XOAUTH2"))
    (let ((access-token (oauth2-token-access-token (gnus-o365-oauth2-token))))
      (when access-token
        (erase-buffer)
        (let ((sequence
               (nnimap-send-command
                "AUTHENTICATE XOAUTH2 %s"
                (base64-encode-string
                 (format "user=%s\001auth=Bearer %s\001\001" user access-token)
                 t)))                   ; t = no line breaks
              response)
          ;; A "+" reply is an error challenge; answer with an empty line
          (when (string-prefix-p
                 "+" (or (nnimap-wait-for-line "^\\(.*\\)\n") ""))
            (process-send-string (get-buffer-process (current-buffer)) "\r\n"))
          (setq response (nnimap-get-response sequence))
          (if (equal (caar response) "OK")
              (cons t response)
            (nnheader-report 'nnimap "%s"
                             (mapconcat (lambda (a) (format "%s" a))
                                        (car response) " "))
            nil))))))
(defun my-o365-credentials (address &rest _)
  "Supply the LSU username and a dummy password; OAuth does the real login."
  (when (member "outlook.office365.com" (ensure-list address))
    (list "jmend46@lsu.edu" "unused")))

(advice-add 'nnimap-credentials :before-until #'my-o365-credentials)
(advice-add 'nnimap-login :before-until #'my-o365-imap-login)

;; Personal Information
(setq user-full-name "Jesse Mendez")
(setq user-mail-address "jmend46@lsu.edu")


;; Threads!  I hate reading un-threaded email -- especially mailing
;; lists.  This helps a ton!
;; (setq gnus-summary-thread-gathering-function 'gnus-gather-threads-by-subject)
;; Also, I prefer to see only the top level message.  If a message has
;; several replies or is part of a thread, only show the first message.
;; `gnus-thread-ignore-subject' will ignore the subject and
;; look at 'In-Reply-To:' and 'References:' headers.
;; (setq gnus-thread-hide-subtree t)
;; (setq gnus-thread-ignore-subject t)


;; (setq gnus-secondary-select-methods
;;              '((nnimap "LSU"
;;                       ;; (nnimap-address "127.0.0.1")
;;                        ;; (nnimap-address "outlook.office365.com")
;;                        ;; (nnimap-server-port "imaps")
;;                        (nnimap-stream tls)
;;                        ;; (nnimap-authenticator xoath2)
;;                       ;; (nnimap-stream plain)
;;                       ;; (nnimap-server-port "993")
;;                       (nnimap-user "jmend46@lsu.edu")
                      ;; (nnmail-expiry-target "nnimap+LSU:Trash"))
               ;; ))

(setq gnus-secondary-select-methods
      '((nnimap "LSU"
                (nnimap-address "outlook.office365.com")
                (nnimap-server-port 993)
                (nnimap-stream ssl)
                (nnimap-user "jmend46@lsu.edu")
                (nnmail-expiry-target "nnimap+LSU:Deleted Items"))
        (nnimap "Gmail"
                (nnimap-address "imap.gmail.com")
                (nnimap-user "jessepmendez79@gmail.com")
                (nnimap-server-port "imaps")
                (nnimap-stream ssl)
                (nnmail-expiry-target "nnimap+gmail:[Gmail]/Trash")
                (nnmail-expiry-wait immediate))))
                ;; (nnmail-expiry-target "nnimap+LSU:Deleted Items"))))

(eval-after-load 'gnus-topic
  '(progn
     ;; (setq gnus-message-archive-group '((format-time-string "sent.%Y")))
     (setq gnus-topic-topology '(("Gnus" visible)
                                 (("Louisiana State University" visible nil nil))
                                 (("Gmail" visible nil nil))))

     ;; key of topic is specified in my sample ".gnus.el"
     (setq gnus-topic-alist '(("Louisiana State University" ; the key of topic
                               "nnimap+LSU:INBOX"
                               "nnimap+LSU:Sent")
                              ("Gmail" ; the key of topic
                               "nnimap+Gmail:Inbox"
                               "nnimap+Gmail:Sent Mail"
                               "nnimap+Gmail:All Mail"
                               "nnimap+Gmail:Drafts"
                               "nnimap+Gmail:Trash")

                              ("Gnus")))))
;; Posting Styles and Replies
(setq gnus-posting-styles
      '(("gmail"
         (address "Jesse Mendez <jessepmendez79@gmail.com>")
         ("X-Message-SMTP-Method"
          "smtp smtp.gmail.com 587 jessepmendez79@gmail.com"))
        ("lsu"
         (address "Jesse Mendez <jmend46@lsu.edu>")
         (signature-file "~/.signature.org")
         ("X-Message-SMTP-Method"
          "smtp localhost 1025 jmend46@lsu.edu"))))
(setq message-dont-reply-to-names
      '("jmend46@lsu.edu"
        "jessepmendez79@gmail.com"))

(define-key message-mode-map (kbd "C-<tab>") 'mail-abbrev-complete-alias)

;; SMTP Servers
(setq send-mail-function 'sendmail-send-it
      smtpmail-default-smtp-server "smtp.gmail.com"
      smtpmail-smtp-service 587
      message-sendmail-envelope-from 'header
      mail-envelope-from 'header)

;; Auth-source pass
(auth-source-pass-enable)
(setq auth-sources '(password-store))
(setq auth-source-do-cache nil)
;; Gnus Register
(setq gnus-registry-max-entries 5000)
(setq gnus-registry-register-all t)
(setq gnus-registry-cache-file "~/.emacs.d/.gnus.registry.eieio")
(setq gnus-registry-ignored-groups
      '(("nntp" t)          ; keep ignoring news groups like gwene
        ("^nnrss" t)
        ("delayed$" t)
        ("drafts$" t)
        ("queue$" t)
        ("^nnmairix:" t)
        ("^nnir:" t)
        ("^nnselect:" t)))  ; search result groups
(gnus-registry-initialize)
(setq gnus-check-new-newsgroups nil)
(setq gnus-read-active-file nil)
(setq gnus-check-bogus-newsgroups nil)
;; Message Mode
(setq message-fill-column nil)
(add-hook 'message-mode-hook 'flyspell-mode)
(add-hook 'message-mode-hook 'visual-line-mode)
