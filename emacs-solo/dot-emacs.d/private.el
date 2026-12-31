;;; private.el --- Emacs Solo (external packages) Configuration --- Init  -*- lexical-binding: t; byte-compile-warnings: (not free-vars unresolved make-local); -*-
(require 'package)
(add-to-list 'package-archives '("melpa" . "https://melpa.org/packages/") t)
;; Comment/uncomment this line to enable MELPA Stable if desired.
;; See `package-archive-priorities` and `package-pinned-packages`.
;; Most users will not need or want to do this.
;; (add-to-list 'package-archives
;;              '("melpa-stable" . "https://stable.melpa.org/packages/") t)
(package-initialize)
;; Allow project-aware grep/search tools work without using consult in org roam (or any directory)
(add-to-list 'project-vc-extra-root-markers ".project-root")
(setq calendar-latitude 30.4515)                   ; These are needed
(setq calendar-longitude -91.1871)                 ; for M-x `sunrise-sunset'
(setq calendar-location-name "Baton Rouge, LA")
(use-package auth-source
  :ensure nil
  :defer t
  :config
  (setq epg-pinentry-mode 'loopback)
  (setq auth-sources
        (list (expand-file-name ".authinfo.gpg" user-emacs-directory)))
  (setq user-full-name "User Name and Surnames"
        user-mail-address "user@mail.com")

  ;; Use `pass` as an auth-source
  (when (file-exists-p "~/.password-store")
    (auth-source-pass-enable)))
(setq plstore-encrypt-to '("jessepmendez79@gmail.com"))
;; Result: ("~/.authinfo.json.gpg" password-store)
(use-package tab-bar
  :ensure nil
  :defer t
  :bind
  (("C-x t <left>"  . tab-bar-history-back)
   ("C-x t <right>" . tab-bar-history-forward)
   ("C-x t P"       . #'emacs-solo/tab-group-from-project)
   ("C-x t g"       . #'emacs-solo/tab-switch-to-group)
   ("C-x t RET"     . #'emacs-solo/tab-select-by-number)
   ("C-x t <tab>"   . #'emacs-solo/tab-next-group)
   ("C-x t <backtab>" . #'emacs-solo/tab-previous-group)
   ("M-<tab>"       . #'emacs-solo/tab-next-group)
   ("M-S-<tab>"     . #'emacs-solo/tab-previous-group)
   (:map tab-bar-mode-map
         ("C-<tab>"           . #'emacs-solo/tab-next-in-group)
         ("C-S-<tab>"         . #'emacs-solo/tab-previous-in-group)
         ("C-<backtab>"       . #'emacs-solo/tab-previous-in-group)
         ("C-S-<iso-lefttab>" . #'emacs-solo/tab-previous-in-group)))
  :custom
  (tab-bar-new-tab-choice t)
  (tab-bar-close-button-show nil)
  (tab-bar-new-button-show nil)
  (tab-bar-tab-hints t)
  (tab-bar-auto-width nil)
  (tab-bar-separator "")
  (tab-bar-format '(tab-bar-format-tabs-groups
                    tab-bar-separator
                    tab-bar-format-align-right
                    tab-bar-format-global))
  :init
  ;;; --- OPTIONAL INTERNAL FN OVERRIDES TO DECORATE NAMES
  (defun emacs-solo/tab-bar-icons-p ()
    "Non-nil when the tab bar is allowed to use glyphs."
    (and (memq 'tab-bar emacs-solo-icon-modules) t))

  (defun tab-bar-tab-name-format-hints (name tab i)
    (let ((open-glyph  (if (and (emacs-solo/tab-bar-icons-p)
                                (char-displayable-p ?⌞))
                           "⌞" "["))
          (close-glyph (if (and (emacs-solo/tab-bar-icons-p)
                                (char-displayable-p ?⌝))
                           "⌝" "]")))
      (if tab-bar-tab-hints
          (if (eq (car tab) 'current-tab)
              (concat (format "  %s%d%s  " open-glyph i close-glyph) "")
            (concat (format "   %d   " i) ""))
        name)))

  (defvar emacs-solo/tab-bar-group-glyphs
    '(:noicons " [p] " :nerd "    " :emoji " 🗂️ ")
    "Glyph shown before the current tab group name, keyed by style.")

  (defun emacs-solo/tab-bar-group-glyph ()
    "Look up the tab group glyph for the current icon style."
    (let* ((style (cond
                   ((not (emacs-solo/tab-bar-icons-p))    :noicons)
                   ((memq 'nerd emacs-solo-icon-modules)  :nerd)
                   (t                                     :emoji)))
           (val (plist-get emacs-solo/tab-bar-group-glyphs style)))
      (if (char-displayable-p (string-to-char (string-trim val)))
          val
        (plist-get emacs-solo/tab-bar-group-glyphs :noicons))))

  ;;; --- MAKE DISABLED GROUP NOT BE RENDERED
  (defun tab-bar-tab-group-format-default (tab _i &optional current-p)
    (if current-p
        (propertize
         (concat (emacs-solo/tab-bar-group-glyph)
                 (funcall tab-bar-tab-group-function tab))
         'face 'tab-bar-tab-group-current)
      ""))

  (defun emacs-solo/tab-bar-toggle-time ()
  "Enable `display-time-mode' when `tab-bar-mode' is on, disable it otherwise."
  (setq display-time-format "%a. %d %b %l:%M %p")
  (if tab-bar-mode
      (display-time-mode 1)
    (display-time-mode -1)))

  (add-hook 'tab-bar-mode-hook #'emacs-solo/tab-bar-toggle-time)

  (defun emacs-solo/tab-select-by-number ()
    "Switch to a tab by its hint number."
    (interactive)
    (let ((num (read-number "Tab number: ")))
      (tab-bar-select-tab num)))

  ;;; --- UTILITIES FUNCTIONS
  (defun emacs-solo/tab-group-from-project ()
    "Call `tab-group` with the current project name as the group."
    (interactive)
    (when-let* ((proj (project-current))
                (name (file-name-nondirectory
                       (directory-file-name (project-root proj)))))
      (tab-group (format "%s" name))))

  (defun emacs-solo/tab-switch-to-group ()
    "Prompt for a tab group and switch to its first tab.
Uses position instead of index field."
    (interactive)
    (let* ((tabs (funcall tab-bar-tabs-function)))
      (let* ((groups (delete-dups (mapcar (lambda (tab)
                                            (funcall tab-bar-tab-group-function tab))
                                          tabs)))
             (group (completing-read "Switch to group: " groups nil t)))
        (let ((i 1) (found nil))
          (dolist (tab tabs)
            (let ((tab-group (funcall tab-bar-tab-group-function tab)))
              (when (and (not found)
                         (string= tab-group group))
                (setq found t)
                (tab-bar-select-tab i)))
            (setq i (1+ i)))))))

  (defun emacs-solo/tab-next-group (&optional backward)
    "Switch to the first tab of the next tab group, cycling around.
With BACKWARD non-nil, cycle to the previous group instead."
    (interactive "P")
    (let* ((tabs (funcall tab-bar-tabs-function))
           (groups (delete-dups
                    (mapcar (lambda (tab)
                              (funcall tab-bar-tab-group-function tab))
                            tabs)))
           (current (funcall tab-bar-tab-group-function
                             (assq 'current-tab tabs))))
      (when (> (length groups) 1)
        (let* ((pos (or (cl-position current groups :test #'equal) 0))
               (next (nth (mod (+ pos (if backward -1 1)) (length groups))
                          groups))
               (i 1) (found nil))
          (dolist (tab tabs)
            (when (and (not found)
                       (equal (funcall tab-bar-tab-group-function tab) next))
              (setq found t)
              (tab-bar-select-tab i))
            (setq i (1+ i)))))))

  (defun emacs-solo/tab-previous-group ()
    "Switch to the first tab of the previous tab group, cycling around."
    (interactive)
    (emacs-solo/tab-next-group t))

  (defun emacs-solo/tab-next-in-group (&optional backward)
    "Switch to the next tab within the current tab's group, cycling around.
With BACKWARD non-nil, cycle to the previous tab instead."
    (interactive "P")
    (let* ((tabs (funcall tab-bar-tabs-function))
           (group (funcall tab-bar-tab-group-function
                           (assq 'current-tab tabs)))
           ;; global 1-based indices of tabs sharing the current group
           (indices (let ((i 0) acc)
                      (dolist (tab tabs (nreverse acc))
                        (setq i (1+ i))
                        (when (equal (funcall tab-bar-tab-group-function tab)
                                     group)
                          (push i acc)))))
           (current (1+ (tab-bar--current-tab-index tabs))))
      (when (> (length indices) 1)
        (let* ((pos (cl-position current indices))
               (next (nth (mod (+ pos (if backward -1 1)) (length indices))
                          indices)))
          (tab-bar-select-tab next)))))

  (defun emacs-solo/tab-previous-in-group ()
    "Switch to the previous tab within the current tab's group, cycling around."
    (interactive)
    (emacs-solo/tab-next-in-group t))

  ;;; --- TURNS ON BY DEFAULT
  (tab-bar-mode 1)
  (tab-bar-history-mode 1))


(add-hook 'tab-bar-mode-hook #'emacs-solo/tab-bar-toggle-time)

(use-package pdf-tools
  :ensure t
 )
(setq doc-view-resolution 600)
;; Org Mode Customizations
(add-hook 'org-mode-hook 'visual-line-mode)
(defun mendez/daily-log-files ()
  "Return a daily log file name for org capture"
  (format-time-string "~/Sync/org/zettelkasten/%Y%m%d0000-%b-%d.org"))
(setq
 org-log-into-drawer t
 org-attach-store-link-p 'file
 org-attach-id-dir "~/Sync/org/roam/assets/"
 org-agenda-files '("~/Sync/org/gtd.org" "~/Sync/org/project.org" "~/Sync/org/todo.org" "~/Sync/org/cal_calendar.org" "~/Sync/org/calendar-beorg.org")
 org-directory "~/Sync/org"
 org-capture-templates
       '(("a" "Capture an Appointment" entry (file "~/Sync/org/cal_calendar.org") "* %?\n%^T")
        ("d" "Daily" entry (file+headline mendez/daily-log-files  "Daily")  "* %^{Title}\n  %?")
        ("r" "Research Log" entry (file+headline mendez/daily-log-files  "Research")  "* %<%I:%M %p> %^{Title}\n  %?" :jump-to-captured t)
        ("i" "Capture an idea to inbox" entry (file "~/Sync/org/inbox.org") "* %?\n")
        ("z" "Zettelkasten" entry
        (file mendez/org-zettel-create-notes-file)
       "* %?\n "))
   org-agenda-custom-commands
   '(
     ("b" "Work Computer [b]ortan" tags-todo "@bortan-someday")
     ("c" "[C]omputer (any)" tags-todo "@computer-someday")
     ("d" "Rea[d]ing List" tags-todo "@read-someday")
     ("e" "[E]rrand" tags-todo "@errand-someday")
     ("h" "[H]ome" tags-todo "@home-someday")
     ("l" "[L]ab" tags-todo "@lab-someday")
     ("u" "Camp[u]s" tags-todo "@campus-someday")
     ("m" "Personal Computer [m]ilo" tags-todo "@milo-someday")
     ("o" "[O]ffice" tags-todo "@office-someday")
     ("p" "[P]hone" tags-todo "@phone-someday")
     ("r" "[R]esearch" tags-todo "@research-someday")
     ("s" "Brain[s]torm" tags-todo "@brainstorm-someday")
     ("W" "Weekly Review"
      ((agenda "" ((org-agenda-span 7))); review upcoming deadlines and appointments
       (tags "inbox")
       (tags-todo "-someday-inbox")					  ; type "l" in the agenda to review logged items
       (stuck "") ; review stuck projects as designated by org-stuck-projects
       (tags "Project-someday+LEVEL=1") ; review all projects (assuming you use todo keywords to designate projects)
       (tags-todo "-someday+TODO=\"WAITING\"")

       (tags "someday+LEVEL=2")))
     ("A" "Ana" agenda ""
      ((org-agenda-files '("~/Sync/org/calendar-beorg.org"))
       (org-agenda-tag-filter-preset '("+aveneriotrejo@gmailcom"))
       (org-agenda-remove-tags t)
       (org-agenda-overriding-header "Ana's Calendar")))
     ("D" "Daily Review "
      ((agenda ""
               ((org-agenda-overriding-header "Completed Tasks")
                (org-agenda-skip-function '(org-agenda-skip-entry-if 'nottodo 'done))
                (org-agenda-span 'day))))))
     org-agenda-tag-filter-preset '("-aveneriotrejo@gmailcom")
     org-refile-allow-creating-parent-nodes t
     org-refile-use-outline-path 'file
     org-outline-path-complete-in-steps nil
     org-refile-targets '((nil :maxlevel . 9)
                        ("~/Sync/org/someday.org" :maxlevel . 9)
                        ("~/Sync/org/gtd.org" :maxlevel . 3)
                        ("~/Sync/org/research.org" :maxlevel . 3)
                        ("~/Sync/org/todo.org" :maxlevel . 3)
                        ("~/Sync/org/project.org" :maxlevel . 9)
                        ("~/Sync/org/cal_calendar.org" :maxlevel . 9))
     org-tags-exclude-from-inheritance '(("project"))
     org-attach-id-dir "~/Sync/org/roam/assets/"
     org-export-allow-bind-keywords t
     org-cite-global-bibliography '("~/Sync/org/roam/ref/zot.bib"))
(global-set-key "\C-cl" 'org-store-link)
(global-set-key "\C-cc" 'org-capture)
(global-set-key "\C-ca" 'org-agenda)
(global-set-key "\C-c." 'org-time-stamp)
(global-set-key "\C-co" 'org-noter)
(global-set-key "\C-ck" 'kill-src-block-at-point)
(global-set-key "\C-cu" 'org-reset-checkbox-state-subtree)
  (with-eval-after-load 'eglot
    (add-to-list
     'eglot-server-programs
     '((tex-mode) "digestif")))
 (add-hook 'tex-mode-hook #'eglot-ensure)
;; (use-package tex-mode
;;   :ensure nil
;;   :hook (latex-mode . eglot-ensure))
;; (require 'oauth2)

  ;;     message-self-insert-commands nil
  ;;     message-expand-name-standard-ui t))
;; (use-package message
;;   :ensure nil
;;   :custom
;;   (message-mail-alias-type 'ecomplete)
;;   ;; (message-self-insert-commands nil)   ; don't pop up completions while typing
;;   (message-expand-name-standard-ui t)  ; use normal completion-at-point / TAB
;;   :hook
;;   ;; Record To/Cc/From/Reply-To of every message you send
;;   (message-sent-hook . message-put-addresses-in-ecomplete))
(use-package message
  :ensure nil
  :custom
  (message-mail-alias-type 'ecomplete)
  ;; (message-self-insert-commands nil)   ; don't pop up completions while typing
  (message-expand-name-standard-ui t)  ; use normal completion-at-point / TAB
  :hook
  ;; Record To/Cc/From/Reply-To of every message you send
  (message-sent . message-put-addresses-in-ecomplete))

(setq mendez/zettle-dir '("~/Sync/org/roam" "~/Sync/org/roam/dailies"))
(defun mendez/zettle-search ()
  "Search Directory"
  (interactive)
  (let ((org-agenda-files mendez/zettle-dir))
  (message "%s"
           org-agenda-files)
  (org-search-view)
  ))

;; Function by Yann Herklotz from his package org-zettelkasten https://git.sr.ht/~ymherklotz/org-zettelkasten/tree/main
;; (defun org-zettelkasten--incr-alpha (ident-part)
;;   "Increments a string of lowercase letters in IDENT-PART."
;;   (let ((carry 0)
;;         (new-list nil)
;;         (rev-list (reverse (string-to-list ident-part))))
;;     (let ((new-val (dolist (ident-el
;;                             (cons (+ (car rev-list) 1) (cdr rev-list))
;;                             (concat new-list))
;;                      (let ((incr-val (+ ident-el carry)))
;;                        (if (<= incr-val ?z)
;;                            (progn
;;                              (setq new-list (cons incr-val new-list))
;;                              (setq carry 0))
;;                          (setq new-list (cons ?a new-list))
;;                          (setq carry 1))))))
;;       (if (< 0 carry) (concat "a" new-val) new-val)
;;       (message new-val))))

;; (require 'org-zettelkasten)
(setq org-zettelkasten-directory "~/Sync/org/zettelkasten/")
(setq org-zettelkasten-mapping-file "~/Sync/org/zettelkasten/org-zettelkasten-index")
;; (org-zettelkasten--incr-alpha "3a4b2")
(defun emacspeak-wizards-execute-asynchronously (key)
  "Read key-sequence, then execute its command on a new thread."
  (interactive (list (read-key-sequence "Key Sequence: ")))
  (let ((l  (local-key-binding key))
        (g (global-key-binding key))
        (k
         (when-let (map(get-text-property (point) 'keymap))
           (lookup-key map key))))
    (cl-flet
        ((do-it (command)
                (make-thread command)
                (message "Running %s on a new thread." command)))
      (cond
       ( (commandp k) (do-it k))
       ( (commandp l) (do-it l))
       ((commandp g) (do-it g))
       (t (error "%s is not bound to a command." key))))))

(global-set-key (kbd "C-' a") 'emacspeak-wizards-execute-asynchronously)
;;→ \chi^{2}

(define-abbrev-table 'global-abbrev-table
    '(;; Arrows
      ("ra" "→")
      ("la" "←")
      ("ua" "↑")
      ("da" "↓")
      ;; Latex neutrino symbols
      ("numu" "\\nu_{\\mu}")
      ("nue" "\\nu_{e}")
      ("nus" "\\nu_{s}")
      ("dm2" "\\Delta{}m^{2}")
      ("dm41" "\\Delta{}m^{2}_{41}")
      ("chi2" "\\chi^{2}")
      ("dchi" "\\Delta\\chi^{2}")
      ("suu" "\\sin^{2}2\\theta_{\\mu\\mu}")
      ("g2" "g^{2}")
      ;; Latex Structure
      ("ft" "\\frametitle{###1###}\n###@###"
       emacs-solo/abbrev--replace-placeholders)
      ;; Utils
      ("isodate" ""
       (lambda () (insert (format "%s" (format-time-string "%Y-%m-%dT%H:%M:%S")))))

      ("uuid" ""
       (lambda () (insert (org-id-uuid))))

      ;; Markdown
      ("cb" "```@\n\n```"
       (lambda () (search-backward "@") (delete-char 1)))

      ;; ORG
      ("ocb" "#+BEGIN_SRC @\n\n#+END_SRC"
       (lambda () (search-backward "@") (delete-char 1)))
      ("oheader" "#+TITLE: ###1###\n#+AUTHOR: ###2###\n#+EMAIL: ###3###\n#+OPTIONS: toc:nil\n"
       emacs-solo/abbrev--replace-placeholders)))
(require 'ox-beamer)


(use-package zk
  :custom
  (zk-directory "~/Sync/org/zettelkasten")
  (zk-file-extension "org")
  :bind
  (("C-c z n" . 'zk-new-note))
  :config
  (setq zk-file-name-separator "-")
  (defun mendez/zk-header-function (title new-id &optional orig-id)
    (insert (format ":PROPERTIES:\n:CUSTOM_ID: %s\n:END:\n#+title: %s\n* " new-id title)))
  (with-eval-after-load 'org
  (with-eval-after-load 'zk
    (require 'zk-org-link)))

)
(use-package pdf-tools
  :config
  (pdf-loader-install))
