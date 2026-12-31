;;; -*- lexical-binding: t -*-

(defun dkj/org-babel-tangle-config ()
  "Automatically tangle our config.org config file when we save it"
  (when (string-equal (file-name-directory (buffer-file-name))
					  (expand-file-name user-emacs-directory))
	;; Dynamic scoping to the rescue
	(let ((org-confirm-babel-evaluate nil))
	  (org-babel-tangle))))

(add-hook 'org-mode-hook (lambda () (add-hook 'after-save-hook #'dkj/org-babel-tangle-config)))

;; Turn off the tool bar and scroll bar
(tool-bar-mode -1)
(scroll-bar-mode -1)
;; Show menu bar in gui and hide in terminal
(if (display-graphic-p)
	(menu-bar-mode 1)
  (menu-bar-mode -1))

;; tab-bar-history-mode replaces winner
(tab-bar-history-mode 1)
(defun dkj/tab-bar-global ()
  (delq nil
		(mapcar (lambda (elt)
				  (let ((label (format-mode-line elt)))
					(unless (string-empty-p label)
					  (if (eq elt 'org-mode-line-string)
						  `(global menu-item ,label org-clock-goto
								   :help "Jump to currently clocked task")
						`(global menu-item ,label ignore)))))
				global-mode-string)))
(setq tab-bar-format
	  '(tab-bar-format-history
		tab-bar-format-tabs
		tab-bar-separator
		tab-bar-fomat-add-tab
		tab-bar-separator
		dkj/tab-bar-global))
;; hide global-mode-string from mode-line since `tab-bar-mode' only does so for
;; `tab-bar-format-global'.
(setq-default mode-line-misc-info
			  (assq-delete-all 'global-mode-string
							   (copy-sequence (default-value 'mode-line-misc-info))))
(tab-bar-mode 1)

;; Show column number in the modeline
(column-number-mode 1)

;; Always prompt before exiting
(defalias 'yes-or-no-p 'y-or-n-p)
(setq confirm-kill-emacs 'y-or-n-p)

(setq ring-bell-function #'ignore)

;; 4 space tabs
(setq-default tab-width 4)

;; cmd for meta on macos
(when (eq system-type 'darwin)
  (setq
   ns-command-modifier 'meta))

;; unbind set-goal column
;; I'm always accidentally pressing these
(global-unset-key (kbd "C-x C-n"))
;; used to be set-fill-column
(global-set-key (kbd "C-x f") #'find-file)
;; used to be transpose-lines
;; I'd rather it fall through to tab stuff (C-x t)
(global-unset-key (kbd "C-x C-t"))

;; Automatically balance windows when they are created or destroyed
(setq window-combination-resize t)

;; I can't see a god damn at this small font size
(defun dkj/font-height (height)
  "Prompts the user for a height and sets the font height.
	 Uses the prefix arg if one is provided."
  (interactive "NHeight: ")
  (set-face-attribute 'default nil :height height))
(dkj/font-height 140)

;; Automatically set view-mode when in a readonly buffer
;; Set a buffer as readonly with C-x C-q
(setq view-read-only t)

;; Box cursor
(setq-default cursor-type 'box)

;; Move to the top or bottom of the buffer when scrolling
(setq scroll-error-top-bottom 1)

;; Bigger global mark ring
(setq global-mark-ring-max 50)

;; Show column 80
(setq-default fill-column 80)
(global-display-fill-column-indicator-mode)

;; Prefer vertical splits in more cases
(setq split-width-threshold 90)
(setq split-height-threshold 100)

;; Backup to the ~/.emacs.d/backups directory
(setq backup-directory-alist
	  `(("." . ,(concat user-emacs-directory "backups"))))

;; Mail sending is configured in the Notmuch package section below.

;; Save minibuffer history across sessions
(savehist-mode 1)

;; Automatically pull changes to files from disk
(when (eq system-type 'android)
  ;; Android shared storage (/storage/emulated/0) uses FUSE; inotify events
  ;; from other apps (e.g. Syncthing) don't reliably reach Emacs, and having a
  ;; watch descriptor causes `auto-revert-handler' to skip mtime polling.
  (setq auto-revert-use-notify nil
        auto-revert-interval 2))
(global-auto-revert-mode 1)

;; Default to lax whitespace in isearch and match any char
(setq search-whitespace-regexp ".*?")
(setq isearch-lax-whitespace t)
(setq isearch-regexp-lax-whitespace nil)

;; Override disabled commands
(put 'narrow-to-region 'disabled nil)

;; Enable recursive minibuffers
(setq enable-recursive-minibuffers t)

;; Make bash the default explicit shell
(setq explicit-shell-file-name (or (executable-find "bash") "/bin/bash"))

;; Use bash_history in shell mode
(add-hook 'shell-mode-hook 'dkj/shell-mode-hook)
(defun dkj/shell-mode-hook ()
  (setq comint-input-ring-file-name "~/.bash_history")
  (comint-read-input-ring t))

;; Don't use a special shell history file in tramp
(setq tramp-histfile-override nil)

;; Increase shell mode history ring
(setq comint-input-ring-size 100000)

;; Terminal settings
(unless (display-graphic-p)
  ;; Let xterm-compatible terminals copy-paste from emacs
  (setq xterm-extra-capabilities '(setSelection))
  ;; Allow the mouse in terminal mode
  (xterm-mouse-mode 1)
  (defun dkj/xterm-mouse-refresh ()
	(interactive)
	(cond ((equal xterm-mouse-mode t)
		   (progn
			 (xterm-mouse-mode -1)
			 (xterm-mouse-mode 1)))
		  (t (xterm-mouse-mode 1))))
  (add-function :after after-focus-change-function
				#'dkj/xterm-mouse-refresh))

;; No maximum terminal buffer sizes
(setq-default comint-buffer-maximum-size 0)
(setq-default term-buffer-maximum-size 0)
(setq-default eshell-buffer-maximum-lines 0)

;; ediff settings [[https://www.youtube.com/watch?v=pSvsAutseO0][from prot]]
(setq ediff-split-window-function 'split-window-horizontally  ; vert
	  ediff-window-setup-function 'ediff-setup-windows-plain) ; no float

;; Made M-x grep use rg by default
(setq grep-command "rg -n -S -H --no-heading -e ")
;; Don't append null-device to greps
;; It's not needed for rg
(setq grep-use-null-device nil)

;; List all files and human-readable sizes in dired
(setq-default dired-listing-switches "-lash")
(require 'dired)
(keymap-unset dired-mode-map "C-t C-t")

;; Don't show eldoc in the minibuffer
(setq-default eldoc-echo-area-use-multiline-p nil)

;; agenda split
(defun dkj/agenda-split ()
  (split-window-right))

;; run async commands in new buffers when old ones are in use
;; without confirmation
(setq async-shell-command-buffer 'new-buffer)

;; Start on agenda buffer
(add-hook 'after-init-hook
          '(lambda ()
             (dkj/open-agenda-main-view '(16))))
(setq initial-buffer-choice (lambda () (get-buffer "*Org Agenda*")))

(defun dkj/cc-cc ()
  "Simulate pressing C-c C-c"
  (interactive)
  (execute-kbd-macro (kbd "C-c C-c")))

(setq-default tool-bar-map
			  `(keymap
				(save-buffer menu-item "Save" save-buffer
							 :enable (and (buffer-modified-p)
										  (buffer-file-name)
										  (menu-bar-non-minibuffer-window-p))
							 :help "Save current buffer to its file"
							 :image ,(find-image
									  (cond
									   ((not (display-color-p))
										'((:type pbm :file "save.pbm" :foreground "black")
										  (:type xbm :file "save.xbm" :foreground "black")
										  (:type xpm :file "low-color/save.xpm")
										  (:type xpm :file "save.xpm")))
									   ((< (display-color-cells) 256)
										'((:type xpm :file "low-color/save.xpm")
										  (:type xpm :file "save.xpm")
										  (:type pbm :file "save.pbm" :foreground "black")
										  (:type xbm :file "save.xbm" :foreground "black")))
									   (t
										'((:type xpm :file "save.xpm")
										  (:type pbm :file "save.pbm" :foreground "black")
										  (:type xbm :file "save.xbm" :foreground "black")))))
							 :label "Save")
				(undo menu-item "Undo" undo
					  :enable (and (not buffer-read-only)
								   (not (eq t buffer-undo-list))
								   (if (eq last-command 'undo)
									   (listp pending-undo-list)
									 (consp buffer-undo-list)))
					  :help "Undo last edits"
					  :image ,(find-image
							   (cond
								((not (display-color-p))
								 '((:type pbm :file "undo.pbm" :foreground "black")
								   (:type xbm :file "undo.xbm" :foreground "black")
								   (:type xpm :file "low-color/undo.xpm")
								   (:type xpm :file "undo.xpm")))
								((< (display-color-cells) 256)
								 '((:type xpm :file "low-color/undo.xpm")
								   (:type xpm :file "undo.xpm")
								   (:type pbm :file "undo.pbm" :foreground "black")
								   (:type xbm :file "undo.xbm" :foreground "black")))
								(t
								 '((:type xpm :file "undo.xpm")
								   (:type pbm :file "undo.pbm" :foreground "black")
								   (:type xbm :file "undo.xbm" :foreground "black")))))
					  :vert-only t)
				(cc-cc menu-item "C-c C-c" dkj/cc-cc
					   :help "C-c C-c"
					   :image ,(find-image
								'((:type xpm :file "print.xpm")
								  (:type pbm :file "print.pbm" :foreground "black")
								  (:type xbm :file "print.xbm" :foreground "black")))
					   :vert-only t)

				(separator-1 "--")

				;; I never use these but maybe they'll be useful
				;; (cut menu-item "Cut" kill-region
				;; 	 :enable (and mark-active (not buffer-read-only))
				;; 	 :help "Cut (kill) text in region between mark and current position"
				;; 	 :image ,(find-image
				;; 			  (cond
				;; 			   ((not (display-color-p))
				;; 				'((:type pbm :file "cut.pbm" :foreground "black")
				;; 				  (:type xbm :file "cut.xbm" :foreground "black")
				;; 				  (:type xpm :file "low-color/cut.xpm")
				;; 				  (:type xpm :file "cut.xpm")))
				;; 			   ((< (display-color-cells) 256)
				;; 				'((:type xpm :file "low-color/cut.xpm")
				;; 				  (:type xpm :file "cut.xpm")
				;; 				  (:type pbm :file "cut.pbm" :foreground "black")
				;; 				  (:type xbm :file "cut.xbm" :foreground "black")))
				;; 			   (t
				;; 				'((:type xpm :file "cut.xpm")
				;; 				  (:type pbm :file "cut.pbm" :foreground "black")
				;; 				  (:type xbm :file "cut.xbm" :foreground "black")))))
				;; 	 :vert-only t)

				;; (paste menu-item "Paste" yank
				;; 	   :enable (and (not buffer-read-only)
				;; 					(or (and (fboundp 'gui-backend-selection-exists-p)
				;; 							 (or (gui-backend-selection-exists-p 'CLIPBOARD)
				;; 								 (gui-backend-selection-exists-p 'PRIMARY)))
				;; 						kill-ring))
				;; 	   :help "Paste (yank) text most recently cut/copied"
				;; 	   :image ,(find-image
				;; 				(cond
				;; 				 ((not (display-color-p))
				;; 				  '((:type pbm :file "paste.pbm" :foreground "black")
				;; 					(:type xbm :file "paste.xbm" :foreground "black")
				;; 					(:type xpm :file "low-color/paste.xpm")
				;; 					(:type xpm :file "paste.xpm")))
				;; 				 ((< (display-color-cells) 256)
				;; 				  '((:type xpm :file "low-color/paste.xpm")
				;; 					(:type xpm :file "paste.xpm")
				;; 					(:type pbm :file "paste.pbm" :foreground "black")
				;; 					(:type xbm :file "paste.xbm" :foreground "black")))
				;; 				 (t
				;; 				  '((:type xpm :file "paste.xpm")
				;; 					(:type pbm :file "paste.pbm" :foreground "black")
				;; 					(:type xbm :file "paste.xbm" :foreground "black")))))
				;; 	   :vert-only t)
				;; (separator-2 "--")
				(agenda menu-item "Agenda" dkj/open-agenda-main-one-window
						:help "Full screen agenda"
						:image ,(find-image
								 '((:type xpm :file "home.xpm")
								   (:type pbm :file "home.pbm" :foreground "black")
								   (:type xbm :file "home.xbm" :foreground "black")))
						:vert-only t)
				(capture menu-item "Capture" org-capture
						 :help "Capture to org-mode"
						 :image ,(find-image
								  '((:type xpm :file "open.xpm")
								    (:type pbm :file "open.pbm" :foreground "black")
								    (:type xbm :file "open.xbm" :foreground "black")))
						 :vert-only t)
				(dictionary menu-item "Dictionary" quick-sdcv-search-at-point
							:help "Look up with sdcv"
							:image ,(find-image
									 '((:type xpm :file "search.xpm")
								       (:type pbm :file "search.pbm" :foreground "black")
								       (:type xbm :file "search.xbm" :foreground "black")))
							:vert-only t)
				(separator-3 "--")))

(defmacro dkj/define-local-tool-bar (mode-or-hook &rest items)
  "Define a custom tool bar map for a mode and attach it.

MODE-OR-HOOK can be the mode name (e.g. `org-agenda-mode') or the
hook name (e.g. `org-agenda-mode-hook').

ITEMS is a list of item definitions, where each definition is:
  (ICON DEF KEY &rest PROPS)"
  (let* ((base-name (replace-regexp-in-string "-hook\\'" "" (symbol-name mode-or-hook)))
         (hook (intern (format "%s-hook" base-name)))
         (map-sym (intern (format "dkj/%s-tool-bar-map" base-name)))
         (func-sym (intern (format "dkj/setup-tool-bar-for-%s" base-name))))
    `(progn
       ;; 1. Define the variable to hold the map
       (defvar ,map-sym
         (let ((map (copy-keymap (default-value 'tool-bar-map))))
           
           ;; Add the custom buttons
           ,@(mapcar (lambda (item)
                       `(tool-bar-local-item ,(nth 0 item)
                                             ,(nth 1 item)
                                             ,(nth 2 item)
                                             map
                                             ,@(nthcdr 3 item)))
                     items)
           map)
         ,(format "Custom tool bar map for `%s'." base-name))

       ;; 2. Define the setup function
       (defun ,func-sym ()
         ,(format "Enable the custom tool bar map in `%s'." base-name)
         (setq-local tool-bar-map ,map-sym))

       ;; 3. Add the setup function to the hook
       (add-hook ',hook #',func-sym))))

(defface dkj/red-face '((t (:background "#960b0b"))) "Face for RED words")
(defface dkj/green-face '((t (:background "#214a2c"))) "Face for GREEN words")
(defface dkj/refactor-face '((t (:background "#630b96"))) "Face for REFACTOR words")

(defun dkj/highlight-words ()
  (interactive)
  (highlight-phrase "RED" 'dkj/red-face)
  (highlight-phrase "GREEN" 'dkj/green-face)
  (highlight-phrase "REFACTOR" 'dkj/refactor-face))

;; Disabled for now cause I'm not using it
;; (add-hook 'window-configuration-change-hook 'dkj/highlight-words)

(define-prefix-command 'dkj-keys)
(global-set-key (kbd "C-t") #'dkj-keys)

;; Easily store links to org headers
(define-key dkj-keys (kbd "C-l") #'org-store-link)
;; Capture something
(define-key dkj-keys (kbd "C-t") #'org-capture)

;; Open the agenda
(define-key dkj-keys (kbd "C-a") #'org-agenda)

(dkj/define-local-tool-bar org-agenda-mode
						   ("gen-changelog" 'org-agenda-todo 'todo
							:help "Trigger org-todo"
							:label "org-todo")
						   ("exit" 'dkj/mobile-org-noter 'mobile-noter
							:help "Switch to agenda item and run mobile-org-noter"
							:label "Noter")
						   ("jump-to" 'org-agenda-schedule 'schedule
							:help "org-agenda-schedule"
							:label "Schedule"))

;; Nicer window history bindings
(define-key dkj-keys (kbd "C-p") #'tab-bar-history-back)
(define-key dkj-keys (kbd "C-n") #'tab-bar-history-forward)

;; Better macro bindings
(define-key dkj-keys (kbd "C-9") #'kmacro-start-macro-or-insert-counter)
(define-key dkj-keys (kbd "C-0") #'kmacro-end-or-call-macro)

;; Binding for grepping
(define-key dkj-keys (kbd "C-/") #'grep)

;; Easily duplicate lines or selections
(define-key dkj-keys (kbd "C-y") #'duplicate-dwim)

;; Quick recompile
(define-key dkj-keys (kbd "C-r") #'recompile)

;; Quick export org to gfm
(define-key dkj-keys (kbd "C-e") #'org-gfm-export-as-markdown)

;; Reserve this for tmux. Previously toggle-input-method
(global-unset-key (kbd "C-\\"))

;; Easier window movement
(global-set-key (kbd "C-x C-1") #'delete-other-windows)
(global-set-key (kbd "C-x C-2") #'split-window-below)
(global-set-key (kbd "C-x C-3") #'split-window-right)
(global-set-key (kbd "C-x C-0") #'delete-window)
(global-set-key (kbd "C-x C-o") #'other-window)

;; Easier buffer/bookmark commands in God mode (swapped so originals stay accessible)
(global-set-key (kbd "C-x C-b") #'switch-to-buffer)
(global-set-key (kbd "C-x b") #'list-buffers)
(global-set-key (kbd "C-x C-k") #'kill-buffer)
(global-set-key (kbd "C-x k") 'kmacro-keymap)
(global-set-key (kbd "C-x C-r") #'bookmark-jump)

;; Use dwim versions of upcase and downcase instead of char/word/region-specific verions
(global-set-key (kbd "M-u") #'upcase-dwim)
(global-set-key (kbd "M-l") #'downcase-dwim)

;; Use cycle-spacing since it replaces just-one-space,
;; delete-horizontal-space, and delete-blank-lines all in one
(global-set-key (kbd "M-SPC") #'cycle-spacing)

;; Bind M-/ to dabbrev-completion instead of dabbrev-expand to use capf
(global-set-key (kbd "M-/") #'dabbrev-completion)

;; Do something useful with these that seems roughly congruent with existing C- vs M- movement semantics
(global-set-key (kbd "M-p") #'previous-logical-line)
(global-set-key (kbd "M-n") #'next-logical-line)

(define-key global-map [menu-bar dkj]
			(cons "DKJ" (make-sparse-keymap "DKJ")))

(define-key global-map
			[menu-bar dkj end-macro]
			'("Macro - End/Call" . kmacro-end-or-call-macro))

(define-key global-map
			[menu-bar dkj begin-macro]
			'("Macro - Begin/Counter" . kmacro-start-macro-or-insert-counter))

(define-key global-map
			[menu-bar dkj open-config]
			'("Open config" . dkj/open-config))

;; C-t C-h to open this file, my config
(defun dkj/open-config ()
  "Open this file."
  (interactive)
  (push-mark)
  (find-file "~/.emacs.d/README.org"))
(define-key dkj-keys (kbd "C-.") #'dkj/open-config)

;; Pulse for a little longer than the default
(setq pulse-delay 0.1)
;; Pulse the line when I get lost
(defun dkj/pulse-line (&rest _)
  "Pulse the current line."
  (pulse-momentary-highlight-one-line (point)))
(dolist (command '(scroll-up-command scroll-down-command
									 recenter-top-bottom other-window))
  (advice-add command :after #'dkj/pulse-line))

(defun dkj/polya (prefix)
  "Insert Polya's How to Solve It steps as headers (or list items)"
  (interactive "P")
  (let ((dkj/polya-headers (lambda ()
							 (org-insert-subheading 1)
							 (insert "Problem")
							 (org-insert-heading)
							 (insert "Plan")
							 (org-insert-heading)
							 (insert "Process")
							 (org-insert-heading)
							 (insert "Past")))
		(dkj/polya-items (lambda ()
						   (org-insert-item)
						   (insert "Problem")
						   (org-insert-item)
						   (insert "Plan")
						   (org-insert-item)
						   (insert "Process")
						   (org-insert-item)
						   (insert "Past"))))
	(if (equal prefix '(4))
		(funcall dkj/polya-items)
	  (funcall dkj/polya-headers))))

(defun dkj/add-q (q)
  (save-excursion
	(org-insert-subheading '(4))
	(insert q)
	(dkj/create-card nil)))

(setq dkj/reading-qs
	  '("What is it about?"
		"How is it argued?"
		"How true is it?"
		"What is the significance?"))
(defun dkj/add-qs ()
  (interactive)
  (seq-do #'dkj/add-q dkj/reading-qs))

(setq org-directory "~/org"
	  org-default-notes-file "~/org/inbox.org"
	  org-id-locations-file "~/org/.org-id-locations"
	  org-startup-truncated nil
	  org-ellipsis ">>"
	  org-id-link-to-org-use-id 't
	  org-image-actual-width 600
	  org-edit-src-content-indentation 0
	  org-columns-default-format "%40ITEM(Task) %17Effort(Estimated Effort){:} %CLOCKSUM"
	  org-global-properties '(("Effort_ALL" .  "10 30 90 270"))
	  ;; Better default header creation
	  org-M-RET-may-split-line '((default . nil))
	  org-clock-out-remove-zero-time-clocks t)

;; work-around  for org-ctags obnoxious behavior
(with-eval-after-load 'org-ctags (setq org-open-link-functions nil))

;; Make inserting new list items a little cleaner
(with-eval-after-load "org"
  (define-key org-mode-map (kbd "M-<return>") #'org-insert-item)
  (define-key org-mode-map (kbd "C-<return>") #'org-insert-heading)
  ;; Swap with org-toggle-checkbox so indirect buffer is easier in God mode
  (define-key org-mode-map (kbd "C-c C-x C-b") #'org-tree-to-indirect-buffer)
  (define-key org-mode-map (kbd "C-c C-x b") #'org-toggle-checkbox))

;; Create a link to an org header interactively
;; using the same backend as refile
;; taken from https://www.reddit.com/r/emacs/comments/qblthi/how_to_link_to_headings_in_another_org_file_with/
(defun dkj/org-id-insert-link ()
  "Insert at point a link to any heading from 'org-agenda-files'."
  (interactive)
  (let ((buffer-pos
		 (org-id-find
		  (org-id-get-with-outline-path-completion '((nil :maxlevel . 100)
													 (org-agenda-files :maxlevel . 5))))))
	(save-excursion
	  (with-current-buffer (get-file-buffer (car buffer-pos))
		(goto-char (cdr buffer-pos))
		(call-interactively 'org-store-link)))
	(org-insert-all-links 1 "" " ")))
(with-eval-after-load "org"
  (define-key org-mode-map (kbd "C-c l") #'dkj/org-id-insert-link))

;; Work around upstream Org bug where `org-agenda-open-link' runs
;; `org-open-at-point' inside `with-current-buffer', tricking `org-id-open'
;; into skipping `switch-to-buffer-other-window' when source and target ID
;; live in the same file.
(defun dkj/org-id-open-ensure-visible (&rest _)
  "Ensure the target buffer of `org-id-open' is displayed in a window."
  (unless (eq (window-buffer) (current-buffer))
    (let ((pos (point))
          (cmd (or (cdr (assq (cdr (assq 'file org-link-frame-setup))
                              '((find-file . switch-to-buffer)
                                (find-file-other-window . switch-to-buffer-other-window)
                                (find-file-other-frame . switch-to-buffer-other-frame))))
                   #'switch-to-buffer-other-window)))
      (funcall cmd (current-buffer))
      (goto-char pos))))
(advice-add 'org-id-open :after #'dkj/org-id-open-ensure-visible)

;; Much more complicated fuzzy-completing clock into header from clock history
;; Written by Gemini
(defun dkj/org-clock-anywhere ()
  "Select a task from clock history and clock in.
   Robust, aligned, and face-safe."
  (interactive)
  (require 'org-clock)
  (unless org-clock-history (org-clock-load))
  (let* ((header-width 60)
         (candidates
          (cl-loop for marker in org-clock-history
                   for buf = (marker-buffer marker)
                   when (and buf (buffer-live-p buf))
                   when (with-current-buffer buf
                          (save-excursion
							(save-restriction
                              (widen)
                              (goto-char marker)
                              (when (org-at-heading-p)
								(let* ((raw (org-link-display-format (org-get-heading t t t t)))
                                       (head (truncate-string-to-width raw header-width 0 nil "..."))
                                       (key (concat head (make-string (max 0 (- header-width (string-width head))) ?\s)
													(propertize (format "\0:%d" (line-number-at-pos)) 'invisible t))))
                                  (cons (propertize key 
													'dkj-todo (org-get-todo-state)
													'dkj-path (mapconcat #'identity (cons (buffer-name) (org-get-outline-path nil t)) "/"))
										marker))))))
                   collect it)))
    (let ((completion-extra-properties
           `(:affixation-function
             (lambda (keys)
               (mapcar (lambda (k)
                         (list k
                               (if-let* ((todo (get-text-property 0 'dkj-todo k)))
                                   (format "%-5s " (propertize todo 'face (org-get-todo-face todo))) 
                                 "      ")
                               (propertize (format "   | %s" (get-text-property 0 'dkj-path k)) 
                                           'face 'org-special-keyword)))
                       keys))))
          (vertico-sort-function nil))
      (when-let* ((sel (completing-read "Clock In: " candidates nil t))
                  (marker (cdr (assoc sel candidates))))
        (with-current-buffer (marker-buffer marker)
          (save-restriction
            (widen)
            (goto-char marker)
            (org-clock-in)))))))
(define-key dkj-keys (kbd "C-i") #'dkj/org-clock-anywhere)

;; "One" button org-add-note to clocked workflow
(defun dkj/create-org-store-log-note-and-save (m)
  (defun dkj/org-store-log-note-and-save () ; This only works with lexical binding
	(org-store-log-note)
	(save-some-buffers t
					   (lambda ()
						 (eq (marker-buffer m) (current-buffer))))))

(defun dkj/org-add-note-clocked ()
  (interactive)
  ;; Marker logic copied from org-clock-goto
  (let* ((recent nil)
		 (m (cond
			 ((org-clocking-p) org-clock-marker)
			 ((and org-clock-goto-may-find-recent-task
				   (car org-clock-history)
				   (marker-buffer (car org-clock-history)))
			  (setq recent t)
			  (car org-clock-history))
			 (t (user-error "No active or recent clock task")))))
	(if recent ;; this is also from org-clock-goto
		(message "No running clock, this is the most recently clocked task"))
	;; Copy and merge org-add-log-setup and org-add-log-note
	;; but using clocked marker, keeping the current window
	;; instead of moving to the target org heading
	;; and not doing extra stuff that's not relevant to this case
	(move-marker org-log-note-marker (marker-position m) (marker-buffer m))
	(setq org-log-note-purpose 'note
		  org-log-note-effective-time (org-current-effective-time)
		  org-log-note-this-command this-command
		  org-log-note-recursion-depth (recursion-depth)
		  org-log-post-message nil) ;; prevents storing the log from sending an extra "Entry repeats" message
	(when (and (equal org-log-note-this-command this-command)
			   (= org-log-note-recursion-depth (recursion-depth)))
	  (setq org-log-note-window-configuration (current-window-configuration))
	  (delete-other-windows)
	  (move-marker org-log-note-return-to (point))
	  (org-switch-to-buffer-other-window "*Org Note*")
	  (erase-buffer)
	  (let ((org-inhibit-startup t)) (org-mode))
	  (insert "# Insert note for this entry.\n# Finish with C-c C-c, or cancel with C-c C-k.\n\n")
	  (when org-log-note-extra (insert org-log-note-extra))
	  (setq-local org-finish-function (dkj/create-org-store-log-note-and-save m))
	  (run-hooks 'org-log-buffer-setup-hook))))
;; (global-set-key (kbd "C-z") #'dkj/org-add-note-clocked)
(global-set-key (kbd "C-z") #'org-clock-goto)

;; Non duplicating async-shell-command
(defun dkj/async-shell-command (command &optional buffer)
  "Run COMMAND asynchronously, but only if a previous async-shell-command
  is not already running (based on the default *async-shell-output* buffer).
  Optional second argument BUFFER is passed to async-shell-command."
  (interactive "sAsync command: ")
  (let* ((output-buffer (or buffer "*Async Shell Command*"))
         (existing-process (get-buffer-process output-buffer)))
    (if existing-process
        ;; A non-nil value means a process is running
        (message "An async shell command is already running in %s! (Process: %s)" 
                 output-buffer (process-name existing-process))
      ;; No running process found
      (async-shell-command command output-buffer))))

(add-to-list 'display-buffer-alist
			 '("*dkj/org-sync*" display-buffer-no-window (nil)))
;; Quickly sync org files through git
(defun dkj/org-sync ()
  (interactive)
  (org-save-all-org-buffers)
  (let ((default-directory "~/org/"))
    (let* ((status (shell-command-to-string "git status -s"))
           (files (replace-regexp-in-string "\n. ." ", " status))
           (files (replace-regexp-in-string "\n" ", " files))
           (files (replace-regexp-in-string ", $" "" files))
           (message (format "[Emacs] %s" files)))
      (dkj/async-shell-command
	   (format "git add -A && git diff-index --quiet HEAD || git commit -m \"%s\" && git pull && git push" message)
	   "*dkj/org-sync*"))))
;; Disabled in favor of Syncthing; handle save/revert cleanly on focus & idle
;; (add-function :after after-focus-change-function #'dkj/org-sync)

(defvar dkj/org--suppress-agenda-refresh nil
  "Non-nil while rebuilding agendas to avoid redundant refresh loops.")

(defvar dkj/org--agenda-refresh-timer nil
  "Debounce timer for refreshing Org Agenda after background reverts.")

(defun dkj/org-synced-buffer-p (&optional buf)
  "Return non-nil if BUF (default current) visits a local Org file in `~/org'."
  (with-current-buffer (or buf (current-buffer))
    (and buffer-file-name
         (not (file-remote-p buffer-file-name))
         (derived-mode-p 'org-mode)
         (file-in-directory-p (file-truename buffer-file-name)
                              (file-truename "~/org")))))

(defun dkj/org-refresh-open-agendas ()
  "Refresh all open `org-agenda-mode' buffers without changing windows."
  (setq dkj/org--agenda-refresh-timer nil)
  (when (and (featurep 'org-agenda)
             (not dkj/org--suppress-agenda-refresh)
             (not (active-minibuffer-window)))
    (let ((dkj/org--suppress-agenda-refresh t))
      (save-window-excursion
        (dolist (buf (buffer-list))
          (when (and (buffer-live-p buf)
                     (with-current-buffer buf
                       (derived-mode-p 'org-agenda-mode)))
            (with-current-buffer buf
              (ignore-errors (org-agenda-redo t)))))))))

(defun dkj/org-schedule-agenda-refresh ()
  "Schedule a debounced refresh of open Org Agenda buffers after a revert."
  (when (and (not dkj/org--suppress-agenda-refresh)
             (dkj/org-synced-buffer-p)
             (featurep 'org-agenda)
             (seq-some (lambda (buf)
                         (with-current-buffer buf
                           (derived-mode-p 'org-agenda-mode)))
                       (buffer-list)))
    (when (timerp dkj/org--agenda-refresh-timer)
      (cancel-timer dkj/org--agenda-refresh-timer))
    (setq dkj/org--agenda-refresh-timer
          (run-with-idle-timer 0.3 nil #'dkj/org-refresh-open-agendas))))

(add-hook 'after-revert-hook #'dkj/org-schedule-agenda-refresh)

(defun dkj/org-save-synced-buffers ()
  "Save modified `~/org' buffers whose files have not changed on disk.
Skips buffers with disk conflicts instead of prompting."
  (let ((conflicts nil))
    (dolist (buf (buffer-list))
      (when (and (buffer-live-p buf)
                 (dkj/org-synced-buffer-p buf))
        (with-current-buffer buf
          (when (buffer-modified-p)
            (if (verify-visited-file-modtime buf)
                (let ((inhibit-message t))
                  (save-buffer))
              (push (buffer-name buf) conflicts))))))
    (when conflicts
      (message "Org sync conflict (unsaved edits + disk changes): %s"
               (string-join (nreverse conflicts) ", ")))))

(defun dkj/org-revert-stale-buffers (&optional refresh-agenda)
  "Revert unmodified `~/org' buffers that have changed on disk.
When REFRESH-AGENDA is non-nil and any buffer was reverted, refresh open
Org Agenda buffers immediately.  Returns the list of reverted buffer names."
  (let ((reverted nil)
        (conflicts nil))
    (let ((dkj/org--suppress-agenda-refresh t))
      (dolist (buf (buffer-list))
        (when (and (buffer-live-p buf)
                   (dkj/org-synced-buffer-p buf))
          (with-current-buffer buf
            (when (and (file-exists-p buffer-file-name)
                       (not (verify-visited-file-modtime buf)))
              (if (buffer-modified-p)
                  (push (buffer-name buf) conflicts)
                (let ((inhibit-message t))
                  (revert-buffer 'ignore-auto 'noconfirm 'preserve-modes))
                (push (buffer-name buf) reverted)))))))
    (when (and reverted refresh-agenda)
      (dkj/org-refresh-open-agendas))
    (when conflicts
      (message "Org sync conflict (unsaved edits + disk changes): %s"
               (string-join (nreverse conflicts) ", ")))
    (when (and reverted (not conflicts))
      (message "Synced Org buffers from disk: %s"
               (string-join (nreverse reverted) ", ")))
    (nreverse reverted)))

(defun dkj/org-handle-focus-change ()
  "Revert stale `~/org' buffers on focus-in; save clean edits on focus-out."
  (let* ((states (mapcar #'frame-focus-state (frame-list)))
         (focused (memq t states))
         (unfocused (and (not focused) (memq nil states))))
    (cond
     (focused (dkj/org-revert-stale-buffers t))
     (unfocused (dkj/org-save-synced-buffers)))))

(add-function :after after-focus-change-function #'dkj/org-handle-focus-change)

;; Auto-save synced `~/org' buffers after brief idle so Syncthing pushes edits
;; promptly across devices, without touching other files or clobbering conflicts.
(setq auto-save-visited-interval 5
      auto-save-visited-predicate
      (lambda ()
        (and (dkj/org-synced-buffer-p)
             (verify-visited-file-modtime (current-buffer)))))
(auto-save-visited-mode 1)

(require 'org-agenda)

;; define a main view to use in the following functions
(defun dkj/agenda-main-view ()
  (org-agenda nil "n"))

;; define a secondary view to use in the following functions
(defun dkj/agenda-main-one-window ()
  (dkj/agenda-main-view)
  (delete-other-windows))

(defun dkj/present-agenda-and-clocked ()
  "Open the agenda and the currently clocked task side by side."
  (interactive)
  (progn
	(dkj/agenda-main-view)
	(delete-other-windows)
	(dkj/agenda-split)
	(org-agenda-redo-all)
	(other-window 1)
	(org-clock-goto)
	(recenter-top-bottom 0)))

(defun dkj/open-agenda-main-view (prefix)
  "Open the main view of my agenda."
  (interactive "P")
  ;; (dkj/org-sync)
  (dkj/org-save-synced-buffers)
  (let ((dkj/org--suppress-agenda-refresh t))
    (dkj/org-revert-stale-buffers))
  (progn
	(if (equal major-mode 'org-agenda-mode) (delete-other-windows))
	(setq current-prefix-arg nil)
	(cond
	 ((equal prefix '(4)) (dkj/present-agenda-and-clocked))
	 ((equal prefix '(16)) (dkj/agenda-main-one-window))
	 (t (dkj/agenda-main-view)))))

;; Revert stale unmodified ~/org buffers before rebuilding an agenda view
(defun dkj/org-agenda-redo-revert-before (&rest _)
  "Revert stale unmodified `~/org' buffers before `org-agenda-redo'."
  (unless dkj/org--suppress-agenda-refresh
    (let ((dkj/org--suppress-agenda-refresh t))
      (dkj/org-revert-stale-buffers))))
(advice-add 'org-agenda-redo :before #'dkj/org-agenda-redo-revert-before)

(defun dkj/open-agenda-main-one-window ()
  (interactive)
  (dkj/open-agenda-main-view '(16)))

(global-set-key (kbd "<next>") #'dkj/open-agenda-main-one-window)

;; Open agenda through the menu bar
(define-key global-map
			[menu-bar dkj open-agenda-main-view]
			'("Open agenda" . dkj/open-agenda-main-view))

;; Open the main view of the agenda
(global-set-key (kbd "C-o") #'dkj/open-agenda-main-view)

;; ~/org for agenda and refile settings
(setq org-agenda-files '("~/org"))
(setq org-refile-targets '((nil :maxlevel . 9) (org-agenda-files :maxlevel . 9))
	  org-outline-path-complete-in-steps nil
	  org-refile-use-outline-path 'file
	  org-agenda-span 'day
	  org-agenda-tags-todo-honor-ignore-options t
	  org-agenda-compact-blocks t)

(defun dkj/agenda-skip-unless-top-level (headings &optional exclude)
  "Skip agenda entry unless its top-level outline heading is in HEADINGS
and none of its outline path headings are in EXCLUDE."
  (let ((path (org-get-outline-path)))
	(unless (and (member (car path) headings)
				 (not (seq-some (lambda (h) (member h exclude)) path)))
	  (or (outline-next-heading) (point-max)))))

(defun dkj/agenda-skip-unless-under (heading)
  "Skip agenda entry unless HEADING appears in its outline path."
  (unless (member heading (org-get-outline-path))
	(or (outline-next-heading) (point-max))))

;; Allow [[agenda:KEY][label]] links to open custom agenda views without confirmation
(with-eval-after-load "ol"
  (org-link-set-parameters
   "agenda"
   :follow (lambda (key &optional _) (org-agenda nil key))))

;; Open my custom agenda view
(setq org-agenda-custom-commands '(("n"
									"Today's agenda"
									((agenda "" ((org-deadline-warning-days 7)))
									 (todo "" ((org-agenda-files '("~/org/inbox.org"))
											   (org-agenda-overriding-header "== Inbox ==")))
									 (todo "BLCK" ((org-agenda-overriding-header "== Blocked ==")))
									 (todo "PROG" ((org-agenda-overriding-header "== In progress ==")))))
								   ("p" . "Pools")
								   ("pf"
									"Fiction books"
									((todo "TODO|PROG"
										   ((org-agenda-files '("~/org/consume.org"))
											(org-agenda-overriding-header "== Fiction ==")
											(org-agenda-todo-ignore-scheduled 'all)
											(org-agenda-prefix-format "  %?|e ")
											(org-agenda-skip-function
											 '(dkj/agenda-skip-unless-under "Fiction"))))))
								   ("pn"
									"Non-fiction books"
									((todo "TODO|PROG"
										   ((org-agenda-files '("~/org/consume.org"))
											(org-agenda-overriding-header "== Non-fiction ==")
											(org-agenda-todo-ignore-scheduled 'all)
											(org-agenda-prefix-format "  %?|e ")
											(org-agenda-skip-function
											 '(dkj/agenda-skip-unless-under "Non-fiction"))))))
								   ("pp"
									"For someone else (People)"
									((todo "TODO|PROG"
										   ((org-agenda-files '("~/org/projects.org"))
											(org-agenda-overriding-header "== For someone else ==")
											(org-agenda-todo-ignore-scheduled 'all)
											(org-agenda-prefix-format "%(dkj/format-n-breadcrumbs 2 1) %s %?|e ")
											(org-agenda-skip-function
											 '(dkj/agenda-skip-unless-top-level '("People") '("Me")))))))
								   ("pm"
									"Misc / Health"
									((todo "TODO|PROG"
										   ((org-agenda-files '("~/org/projects.org"))
											(org-agenda-overriding-header "== Misc / Health ==")
											(org-agenda-todo-ignore-scheduled 'all)
											(org-agenda-prefix-format "%(dkj/format-n-breadcrumbs breadcrumbs-to-format) %s %?|e ")
											(org-agenda-skip-function
											 '(dkj/agenda-skip-unless-top-level '("Misc" "Health")))))))
								   ("pr"
									"Articles & Papers"
									((todo "TODO|PROG"
										   ((org-agenda-files '("~/org/consume.org"))
											(org-agenda-overriding-header "== Articles & Papers ==")
											(org-agenda-todo-ignore-scheduled 'all)
											(org-agenda-prefix-format "%(dkj/format-n-breadcrumbs breadcrumbs-to-format) %s %?|e ")
											(org-agenda-skip-function
											 '(dkj/agenda-skip-unless-top-level '("Articles" "Papers")))))))
								   ("pa"
									"All 15m drill pools"
									((todo "TODO|PROG"
										   ((org-agenda-files '("~/org/projects.org"))
											(org-agenda-overriding-header "== For someone else ==")
											(org-agenda-todo-ignore-scheduled 'all)
											(org-agenda-prefix-format "%(dkj/format-n-breadcrumbs 2 1) %s %?|e ")
											(org-agenda-skip-function
											 '(dkj/agenda-skip-unless-top-level '("People") '("Me")))))
									 (todo "TODO|PROG"
										   ((org-agenda-files '("~/org/projects.org"))
											(org-agenda-overriding-header "== Misc / Health ==")
											(org-agenda-todo-ignore-scheduled 'all)
											(org-agenda-prefix-format "%(dkj/format-n-breadcrumbs breadcrumbs-to-format) %s %?|e ")
											(org-agenda-skip-function
											 '(dkj/agenda-skip-unless-top-level '("Misc" "Health")))))))
								   ("h"
									"Next steps at home organized by sizes"
									((tags-todo "+@home/TODO" ((org-agenda-todo-ignore-deadlines 'all)
															   (org-agenda-todo-ignore-scheduled 'all)))))
								   ("o"
									"Next steps at anywhere organized by sizes"
									((tags-todo "+@out/TODO" ((org-agenda-todo-ignore-deadlines 'all)
															  (org-agenda-todo-ignore-scheduled 'all)))))))

;; Agenda sorting order
(setq org-agenda-sorting-strategy '((agenda time-up todo-state-down deadline-down category-keep effort-down)
									(todo todo-state-down category-keep effort-down)
									(tags todo-state-down effort-down)
									(search category-keep effort-down)))

;; Agenda clockreport settings
(setq org-agenda-clockreport-parameter-plist '(:link t :maxlevel 6 :tags t))

(defun dkj/format-n-breadcrumbs (n &optional drop)
  "Formats the first and last n-1 headers for an org item for my agenda.
When DROP is non-nil, drop that many leading outline headers first."
  (let* ((raw (when (derived-mode-p 'org-mode)
				(org-get-outline-path)))
		 (breadcrumbs (nthcdr (or drop 0) raw))
		 (blength (length breadcrumbs))
		 (extra (if (> blength n) '(".") '()))
		 (first (if breadcrumbs
					(cons (car breadcrumbs) extra)
				  '()))
		 (n1 (max (- (min blength n) 1) 0))
		 (last-n (if (> n1 0)
					 (seq-subseq breadcrumbs
								 (- blength n1)
								 blength)
				   '())))
	(format "%-25.25s" (string-join (append first last-n) ">"))))

;; Number of breadcrumbs to format into my agenda prefix
(setq breadcrumbs-to-format 2)

;; Concise scheduling text
(setq org-agenda-scheduled-leaders '("S" "S-%d")
      org-agenda-deadline-leaders '("D" "D%d" "D-%d"))

;; prefix to use top level header instead of file name in todo list
(setq org-agenda-prefix-format
	  '((agenda . "%(dkj/format-n-breadcrumbs breadcrumbs-to-format) %?-12t%?|e % s")
		(todo . "%(dkj/format-n-breadcrumbs breadcrumbs-to-format) %s %?|e ")
		(tags . "%(dkj/format-n-breadcrumbs breadcrumbs-to-format) %s %?|e ")
		(search . "%-12:c %?|e ")))

;; Remap h (org-agenda-holidays) to org-revert-all-org-buffers
(with-eval-after-load "org"
  (define-key org-agenda-mode-map (kbd "h") #'org-revert-all-org-buffers)
  (define-key org-agenda-mode-map (kbd "C-c C-x C-b") #'org-agenda-tree-to-indirect-buffer))

(setq org-agenda-log-mode-items '(closed clock state))

;; Notify via `alert' (macOS osx-notifier / Android notifications) when clocked time hits :Effort:
(setq org-show-notification-handler
      (lambda (msg)
        (if (require 'alert nil t)
            (alert msg :title "Org Clock" :severity 'high)
          (message "%s" msg))))

(defun dkj/books-finished-in-year (&optional year)
  "Show all books marked DONE in YEAR from ~/org/consume.org, sorted by finish date."
  (interactive
   (list (string-to-number
          (read-string "Year: " (format-time-string "%Y")))))
  (let* ((year (or year (string-to-number (format-time-string "%Y"))))
         (year-re (format "\\[%04d-\\([0-9][0-9]-[0-9][0-9]\\)" year))
         (file (expand-file-name "~/org/consume.org"))
         (results '()))
    (with-current-buffer (find-file-noselect file)
      (org-with-wide-buffer
       (goto-char (point-min))
       (when (re-search-forward "^\\* Books$" nil t)
         (save-restriction
           (org-narrow-to-subtree)
           (org-map-entries
            (lambda ()
              (when (and (string= (org-get-todo-state) "DONE")
                         (not (save-excursion
                                (let (has-todo-ancestor)
                                  (while (and (not has-todo-ancestor)
                                              (org-up-heading-safe))
                                    (when (org-get-todo-state)
                                      (setq has-todo-ancestor t)))
                                  has-todo-ancestor))))
                (let* ((entry-end (save-excursion
                                    (or (outline-next-heading) (point-max))))
                       (date
                        (save-excursion
                          (when (re-search-forward
                                 (concat "\\(?:CLOSED:\\|- State \"DONE\"[^\n]*\\) *" year-re)
                                 entry-end t)
                            (format "%04d-%s" year (match-string 1))))))
                  (when date
                    (let* ((path (org-get-outline-path))
                           (section (or (nth 1 path) "Books"))
                           (title (org-get-heading t t t t))
                           (id (org-entry-get nil "ID"))
                           (line (line-number-at-pos nil t)))
                      (push (list date section title id line) results))))))
            nil 'tree)))))
    (setq results (sort results (lambda (a b) (string< (car a) (car b)))))
    (let ((buf (get-buffer-create (format "*Books Finished (%d)*" year))))
      (with-current-buffer buf
        (let ((inhibit-read-only t))
          (erase-buffer)
          (org-mode)
          (insert (format "#+title: Books Finished in %d (%d total)\n\n" year (length results)))
          (dolist (item results)
            (pcase-let ((`(,date ,section ,title ,id ,line) item))
              (let ((link (if id
                              (format "id:%s" id)
                            (format "file:%s::%d" file line))))
                (insert (format "- %s [%s] [[%s][%s]]\n" date section link title)))))
          (goto-char (point-min)))
        (view-mode 1))
      (pop-to-buffer buf))))

(setq org-todo-keywords
	  '((sequence "TODO(t)" "PROG(p)" "BLCK(b)" "|" "DONE(d!)" "CNCL(c!)"))
	  org-clock-into-drawer t
	  org-log-into-drawer t)

;; Switch to "PROG" when clocked in, if the header is a TODO
(defun dkj/prog-when-clock-if-todo (state)
  (message state)
  (cond ((equal state nil) state)
		(org-capture-mode state)
		(t "PROG")))
(setq org-clock-in-switch-to-state #'dkj/prog-when-clock-if-todo)

(defun dkj/insert-todo-block ()
  (interactive)
  (org-insert-todo-heading-respect-content)
  (org-set-tags "BLOCK")
  (insert " "))
(global-set-key (kbd "C-c z") #'dkj/insert-todo-block)

;; Auto-update parent TODOs based on children's state
(defun dkj/org-summary-todo (n-done n-not-done)
  "Switch entry to DONE when all subentries are done, to TODO otherwise."
  (let (org-log-done org-todo-log-states) ; turn off logging
	(org-todo (if (= n-not-done 0) "DONE" "TODO"))))

(add-hook 'org-after-todo-statistics-hook #'dkj/org-summary-todo)

(setq org-tag-persistent-alist '(;; Contexts
								 ("@home" . ?h)
								 ("@out" . ?o)))

(require 'org-capture)
(setq org-capture-templates
	  (quote (("t" "Todo" entry (file "~/org/inbox.org")
			   "* TODO %?\n%U\n" :clock-in t :clock-resume t)
			  ("m" "Meeting" entry (file+olp+datetree "~/org/meetings.org")
			   "* TODO %^{Meeting Title} :MEETING:\n%U\n%?" :clock-in t :clock-resume t)
			  ("j" "Journal" entry (file+olp+datetree "~/org/journal.org")
			   "* %? :JOURNAL:\n%U\n" :clock-in t :clock-keep t))))

;; Show lots of clocking history so it's easy to pick items off the C-t C-i list
(setq org-clock-history-length 40)
;; Resume clocking task on clock-in if the clock is open
(setq org-clock-in-resume t)
;; Save the running clock and all clock history when exiting Emacs, load it on startup
(setq org-clock-persist t)
(org-clock-persistence-insinuate)
;; Autosave clock metadata
(run-at-time nil 300 'org-clock-save)
;; Set clock duration format to never aggregate up to days
(setq org-duration-format (quote h:mm))

;; Define things that show up as issues in clock check (v c in org-agenda)
;; Only thing I've changed is lowering the default max-gap from 5 minutes to 1
;; and lowering the default max-duration from 10 hours to 5 hours.
(setq org-agenda-clock-consistency-checks '(:max-duration "5:00"
														  :min-duration 0
														  :max-gap "0:01"
														  :gap-ok-around
														  ("4:00")
														  :default-face
														  ((:background "DarkRed")
														   (:foreground "white"))
														  :overlap-face nil
														  :gap-face nil
														  :no-end-time-face nil
														  :long-face nil
														  :short-face nil))

  ;;;;; LOG BASED WORKFLOW BINDINGS I WANT TO KEEP HERE FOR NOW ;;;;;
;; (defun dkj/log-at-marker (marker)
;;   (pop-to-buffer-same-window (marker-buffer marker))
;;   (goto-char marker)
;;   (org-insert-heading '(4))
;;   (when (org-clocking-p) (org-clock-out))
;;   (org-clock-in))

;; (defun dkj/get-log-end-marker ()
;;   (let ((logb (get-buffer "log.org")))
;;     (set-marker (make-marker) (+ 1 (buffer-size logb)) logb)))

;; (defun dkj/smart-log ()
;;   (let ((jump-marker (cond
;; 		      ;; If in the log, log at point
;; 		      ((string= (buffer-name (window-buffer (minibuffer-selected-window)))
;; 				"log.org")
;; 		       (point-marker))
;; 		      ;; If clocked in log, log at clocked
;; 		      ((and (org-clocking-p)
;; 			    (string= (buffer-name (marker-buffer org-clock-marker))
;; 				     "log.org"))
;; 		       org-clock-marker)
;; 		      ;; Else log at end
;; 		      (t
;; 		       (dkj/get-log-end-marker)))))
;;     (dkj/log-at-marker jump-marker)))

;; (defun dkj/log-at-end ()
;;   (dkj/log-at-marker (dkj/get-log-end-marker)))

;; (defun dkj/new-log ()
;;   (interactive)
;;   (cond
;;    ((equal current-prefix-arg nil) (dkj/smart-log))
;;    ((equal current-prefix-arg '(4)) (dkj/log-at-end))))

;; (define-key dkj-keys (kbd "C-<return>") #'dkj/new-log)

(setq org-export-with-sub-superscripts nil
	  org-export-with-section-numbers nil
	  org-export-with-toc nil
	  org-export-headline-levels 10
	  org-export-use-babel nil)

(setq org-icalendar-store-UID 't
	  org-icalendar-use-deadline '(event-if-todo-not-done event-if-not-todo)
	  org-icalendar-use-scheduled '(event-if-todo-not-done event-if-not-todo)
	  org-icalendar-scheduled-summary-prefix "S: "
	  org-icalendar-deadline-summary-prefix "DL: "
	  org-icalendar-combined-name "David Org Export"
	  org-agenda-default-appointment-duration 30
	  dkj/org-ical-agenda-files '("inbox.org"
								  "init.org"
								  "journal.org"
								  "meetings.org"
								  "projects.org"
								  "consume.org"))

(defun dkj/org-ical-export ()
  (interactive)
  (setq current-agenda-files org-agenda-files)
  (setq org-agenda-files dkj/org-ical-agenda-files)
  (org-icalendar-combine-agenda-files)
  (setq org-agenda-files current-agenda-files))

(setq org-export-backends '(ascii html icalendar latex md odt))

(dkj/define-local-tool-bar org-mode
						   ("gen-changelog" 'org-todo 'todo
							:help "Trigger org-todo"
							:label "org-todo")
						   ("exit" 'dkj/mobile-org-noter 'mobile-noter
							:help "Switch to agenda item and run mobile-org-noter"
							:label "Noter"))

(define-skeleton dkj/org-bash-block
  "Inserts a bash source block" nil
  "#+begin_src bash" \n
  _ \n
  "#+end_src")
(define-key dkj-keys (kbd "C-b") #'dkj/org-bash-block)

;; Initialize package sources
(require 'package)
(setq package-archives '(("melpa" . "https://melpa.org/packages/")
						 ("org" . "https://orgmode.org/elpa/")
						 ("elpa" . "https://elpa.gnu.org/packages/")
						 ("nongnu" . "https://elpa.nongnu.org/nongnu/")))
(package-initialize)

;; Initialize use-package on non-Linux platforms
(unless (package-installed-p 'use-package)
  (package-refresh-contents)
  (package-install 'use-package))

(require 'use-package)
(setq use-package-always-ensure t)
(setq use-package-compute-statistics t)

(use-package auto-package-update
  :custom
  (package-install-upgrade-built-in t)
  (auto-package-update-interval 7)
  (auto-package-update-prompt-before-update t)
  (auto-package-update-hide-results t)
  :config
  (auto-package-update-maybe)
  (auto-package-update-at-time "09:00"))

(use-package tramp
    :ensure t)

;; Manual which-key
(setq which-key-show-early-on-C-h t
      which-key-idle-delay 1e6 ; 11 days
      which-key-idle-secondary-delay 0.05)

(use-package which-key
  :config
  (which-key-mode))

(use-package gcmh
  :init
  (gcmh-mode 1))

;; Themes that I like to have available
(use-package modus-themes) ;; built in now, but to get the tinted themes we need the package, I think
(use-package gruvbox-theme)
(use-package material-theme)

;; Some modus theme customization
(setq modus-themes-org-blocks 'gray-background)

;; Light and dark themes I'm using currently
(setq dkj/theme-light 'modus-operandi-tinted)
(setq dkj/theme-dark 'modus-vivendi-tinted)
;; Terminal settings
(unless (display-graphic-p)
  (setq dkj/theme-dark 'modus-vivendi))


;; Function to swap between light and dark theme
(defun dkj/swap-themes ()
  (interactive)
  (let ((current-theme (car custom-enabled-themes)))
	(mapc #'disable-theme custom-enabled-themes)
	(load-theme (cond
				 ((eq current-theme dkj/theme-light) dkj/theme-dark)
				 ((eq current-theme dkj/theme-dark) dkj/theme-light))
				t)))

;; Bind swapping between light and dark theme to "C-t C-\"
(define-key dkj-keys (kbd "C-\\") #'dkj/swap-themes)

;; Default to dark theme
(load-theme dkj/theme-dark t)

;; Overrides suspend-frame
(global-set-key (kbd "C-x C-z") #'repeat)

(use-package dot-mode
  :config
  (dot-mode 1)
  (global-dot-mode 1))

;; Remap the default dot-mode bindings to not conflict with my Embark bindings
(with-eval-after-load "dot-mode"
  (define-key dot-mode-map (kbd "C-.") nil)
  (define-key dot-mode-map (kbd "C-M-.") nil)
  (define-key dot-mode-map (kbd "C-c .") nil)
  (define-key dot-mode-map (kbd "C-x .") #'dot-mode-execute)
  (define-key dot-mode-map (kbd "C-x C-.") #'dot-mode-execute)
  (define-key dot-mode-map (kbd "C-x C-M-.") #'dot-mode-override))

(use-package magit)

(use-package marginalia
  :ensure t
  :bind
  (:map minibuffer-local-map
		("M-A" . marginalia-cycle))
  :init
  (marginalia-mode))

(use-package orderless
  :init
  (setq completion-styles '(orderless initials basic)
		completion-category-defaults nil
		completion-category-overrides '((file (styles partial-completion)))))

;; Enable vertico
(use-package vertico
  :init
  (vertico-mode)

  ;; Different scroll margin
  (setq vertico-scroll-margin 1)

  ;; Show more candidates
  ;; (setq vertico-count 20)

  ;; Grow and shrink the Vertico minibuffer
  ;; (setq vertico-resize t)

  ;; Optionally enable cycling for `vertico-next' and `vertico-previous'.
  (setq vertico-cycle t)

  ;; enable the mouse
  (vertico-mouse-mode 1))

(use-package corfu
  :custom
  (corfu-cycle t)                ;; Enable cycling for 'corfu-next/previous'
  (corfu-quit-at-boundary nil)   ;; Never quit at completion boundary
  (corfu-scroll-margin 1)        ;; Use scroll margin
  :init
  (global-corfu-mode))

;; Enable indentation+completion using the TAB key.
(setq tab-always-indent 'complete)

(when (version< emacs-version "31")
  ;; This isn't needed in Emacs 31, but I don't have that everywhere yet
  (use-package corfu-terminal
	:init
	(unless (display-graphic-p)
	  (corfu-terminal-mode +1))))

(use-package embark
  :ensure t
  :bind
  (("C-." . embark-act)         ;; pick some comfortable binding
   ("C-," . embark-export)      ;; good alternative: M-.
   ("C-h B" . embark-bindings)) ;; alternative for `describe-bindings'
  (:map org-mode-map
		("C-," . embark-export))
  :init
  ;; Optionally replace the key help with a completing-read interface
  (setq prefix-help-command #'embark-prefix-help-command)
  ;; Use the minimal indicator instead of the default mixed indicator
  (setq embark-indicators '(embark-minimal-indicator embark-highlight-indicator embark-isearch-highlight-indicator))
  :config
  ;; Hide the mode line of the Embark live/completions buffers
  (add-to-list 'display-buffer-alist
			   '("\\`\\*Embark Collect \\(Live\\|Completions\\)\\*"
				 nil
				 (window-parameters (mode-line-format . none)))))

(setq embark-quit-after-action nil)

(use-package markdown-mode)

(use-package racket-mode)

(use-package gdscript-mode)

(use-package go-mode)

;; execute Go in org source blocks
(use-package ob-go)

(use-package elixir-mode)

(use-package lean4-mode
  :vc (:url "https://github.com/leanprover-community/lean4-mode.git" :rev :newest)
  :defer t
  :config
  ;; Silence "Unknown request method: workspace/inlayHint/refresh" warnings
  ;; from Lean 4's LSP server, which lsp-mode doesn't handle yet.
  (when-let* ((client (gethash 'lean4-lsp lsp-clients)))
    (puthash "workspace/inlayHint/refresh"
             (lambda (_workspace _params) nil)
             (lsp--client-request-handlers client))))

;; Inline Lean 4 in Org-mode: Org-babel (C-c C-c) and live LSP in org-src (C-c ')
(defvar org-babel-default-header-args:lean4
  '((:results . "output verbatim"))
  "Default header arguments for Lean 4 Org-babel source blocks.")

(defvar org-babel-default-header-args:lean
  org-babel-default-header-args:lean4
  "Default header arguments for `lean' Org-babel source blocks.")

(defun dkj/lean4--find-lake-root (dir)
  "Return the nearest ancestor of DIR containing a Lake configuration, or nil."
  (when dir
    (or (locate-dominating-file dir "lakefile.lean")
        (locate-dominating-file dir "lakefile.toml"))))

(defun org-babel-execute:lean4 (body params)
  "Execute a Lean 4 source block BODY with header PARAMS via `lean --stdin'.
Uses `lake env lean --stdin' when the block's directory is inside a Lake project."
  (let* ((full-body (org-babel-expand-body:generic body params))
         (cmdline (cdr (assq :cmdline params)))
         (extra-args (if (and (stringp cmdline) (not (string-empty-p cmdline)))
                         (split-string-and-unquote cmdline)
                       nil))
         (lean-exe (or (and (boundp 'lean4-executable-name) lean4-executable-name)
                       "lean"))
         (lake-exe (or (and (boundp 'lean4-lake-name) lean4-lake-name)
                       "lake"))
         (lake-root (dkj/lean4--find-lake-root default-directory))
         (default-directory (or lake-root default-directory))
         (program (if lake-root lake-exe lean-exe))
         (args (if lake-root
                   (append (list "env" lean-exe "--stdin") extra-args)
                 (cons "--stdin" extra-args))))
    (unless (executable-find program)
      (user-error "Executable %S not found in `exec-path'" program))
    (with-temp-buffer
      (let ((out-buf (current-buffer)))
        (with-temp-buffer
          (insert full-body)
          (unless (bolp) (insert "\n"))
          (apply #'call-process-region
                 (point-min) (point-max)
                 program nil (list out-buf t) nil args)))
      (string-trim-right (buffer-string)))))

(defalias 'org-babel-execute:lean #'org-babel-execute:lean4)

(defvar-local dkj/lean4-org-src--temp-file nil
  "Temporary `.lean' file backing a `lean4-mode' `org-src' edit buffer.")

(defun dkj/lean4-org-src--cleanup ()
  "Delete the temporary `.lean' file created for this `org-src' buffer."
  (when (and dkj/lean4-org-src--temp-file
             (file-exists-p dkj/lean4-org-src--temp-file))
    (ignore-errors (delete-file dkj/lean4-org-src--temp-file))))

(defun dkj/lean4-org-src--sync-temp-file (&rest _)
  "Sync edited `org-src' buffer contents to its backing temp `.lean' file."
  (when dkj/lean4-org-src--temp-file
    (write-region (point-min) (point-max) dkj/lean4-org-src--temp-file nil 'silent)))

(defun dkj/lean4-org-src-setup ()
  "Attach `lsp-mode' (and `lean4-info') to `lean4-mode' `org-src' edit buffers.
Skip transient invisible edit buffers (e.g. `org-babel-do-in-edit-buffer'
triggered on RET/TAB indentation)."
  (when (and (derived-mode-p 'lean4-mode)
             (not buffer-file-name)
             (not (eq org-src-window-setup 'switch-invisibly)))
    (let* ((params (and (bound-and-true-p org-src--babel-info)
                        (nth 2 org-src--babel-info)))
           (block-dir (let ((d (cdr (assq :dir params))))
                        (and (stringp d) (expand-file-name d))))
           (lake-root (dkj/lean4--find-lake-root block-dir))
           (scratch-dir (or (and lake-root block-dir)
                            (expand-file-name ".cache/lean4-org-src/"
                                              user-emacs-directory)))
           (workspace-root (or lake-root scratch-dir)))
      (make-directory scratch-dir t)
      (let ((tmp-file (make-temp-file (expand-file-name "org-src-" scratch-dir)
                                      nil ".lean")))
        (write-region (point-min) (point-max) tmp-file nil 'silent)
        (setq-local dkj/lean4-org-src--temp-file tmp-file)
        (setq-local buffer-file-name tmp-file)
        (setq-local default-directory scratch-dir)
        (auto-save-mode -1)
        (add-hook 'kill-buffer-hook #'dkj/lean4-org-src--cleanup t t)
        (when (fboundp 'lsp-workspace-folders-add)
          (lsp-workspace-folders-add workspace-root))
        (when (and (fboundp 'lsp) (not (bound-and-true-p lsp-mode)))
          (lsp))))))

(with-eval-after-load 'lean4-mode
  (advice-add 'lean4-execute :before #'dkj/lean4-org-src--sync-temp-file))

(with-eval-after-load 'org-src
  (add-to-list 'org-src-lang-modes '("lean" . lean4))
  (add-to-list 'org-src-lang-modes '("lean4" . lean4))
  (add-hook 'org-src-mode-hook #'dkj/lean4-org-src-setup t))

(use-package ob-go)

(org-babel-do-load-languages
 'org-babel-load-languages
 '((python . t)
   (plantuml . t)
   (go . t)
   (shell . t)))

;; Don't ask for permission
(setq org-confirm-babel-evaluate nil)

(setq org-babel-python-command "python3")

(setq org-plantuml-exec-mode 'plantuml)

(defun dkj/extract-code-block-noweb (name)
  "Extracts a block of code from an org code block,
surrounding it with a new named code block,
and leaving a noweb reference in its place."
  (interactive "MName: " name)
  (let* ((rb (region-beginning))
		 (re (region-end))
		 (region (buffer-substring-no-properties rb re))
		 (lang (car (ignore-errors (org-babel-get-src-block-info))))
		 (noweb-ref (format "<<%s>>" name))
		 (newblock (format "#+name: %s\n#+begin_src %s :noweb yes\n%s\n#+end_src"
						   name
						   lang
						   region)))
	(delete-region rb re)
	(kill-new newblock)
	(insert noweb-ref)
	(indent-region rb re)))
(define-key dkj-keys (kbd "C-k") #'dkj/extract-code-block-noweb)

;; Back up and autosave into directories, instead of all over the place
(make-directory "~/.emacs_backups/" t)
(make-directory "~/.emacs_autosave/" t)
(setq auto-save-file-name-transforms '((".*" "~/.emacs_autosave/" t)))
(setq backup-directory-alist '(("." . "~/.emacs_backups/")))

;; Back up by copying instead of moving
(setq backup-by-copying t)

;; Disable lockfiles (.# symlinks fail on Android shared storage and create sync noise)
(setq create-lockfiles nil)

;; Nobody uses double spaces at the end of sentences anymore
(setq sentence-end-double-space nil)

;; Guess indent style from the surrounding file and directory
(unless (package-installed-p 'dtrt-indent) (package-install 'dtrt-indent))
(setq dtrt-indent-global-mode t)

;; Show trailing whitespace
(setq show-trailing-whitespace t)

(use-package kkp
  :ensure t
  :config
  ;; (setq kkp-alt-modifier 'alt) ;; use this if you want to map the Alt keyboard modifier to Alt in Emacs (and not to Meta)
  (global-kkp-mode +1))

;; From https://karthinks.com/software/avy-can-do-anything/
(defun avy-action-embark (pt)
  (unwind-protect
	  (save-excursion
		(goto-char pt)
		(embark-act))
	(select-window
	 (cdr (ring-ref avy-ring 0))))
  t)

(use-package avy
  :ensure t
  :bind
  (("C-'" . #'avy-goto-char-2))
  (:map org-mode-map
		("C-'" . #'avy-goto-char-2))
  (:map isearch-mode-map
		("C-'" . #'avy-isearch))
  :config
  (setq avy-timeout-seconds 0.25
		avy-single-candidate-jump nil)
  (setf (alist-get ?. avy-dispatch-alist) 'avy-action-embark))

(use-package ace-window
  :ensure t
  :bind
  (("C-M-'" . ace-window))
  :config
  (setq aw-keys '(?a ?s ?d ?f ?g ?h ?j ?k ?l)
		aw-dispatch-always t))

(use-package vundo)

(with-eval-after-load "tetris-mode"
  (define-key tetris-mode-map (kbd "z") #'tetris-rotate-next)
  (define-key tetris-mode-map (kbd "x") #'tetris-rotate-prev)
  (define-key tetris-mode-map (kbd "<up>") #'tetris-move-bottom))

(use-package doc-view
  :bind
  (:map doc-view-mode-map
		("<volume-down>" . #'doc-view-scroll-up-or-next-page)
		("<volume-up>" .  #'doc-view-scroll-down-or-previous-page)))

(defcustom dkj/pdf-save-place-file
  (expand-file-name "pdf-places" org-directory)
  "File storing last-visited page numbers for PDF files (like `nov-places')."
  :type 'file
  :group 'pdf-view)

(defvar-local dkj/pdf--place-restored nil
  "Non-nil once `dkj/pdf-restore-place' has run for this PDF buffer.")

(defun dkj/pdf-place-key (&optional file)
  "Return a portable key for PDF FILE across Android and desktop."
  (let* ((file-abs (expand-file-name (or file buffer-file-name)))
         (org-dir (file-name-as-directory (expand-file-name org-directory)))
         (file-true (file-truename file-abs))
         (org-dir-true (file-name-as-directory (file-truename org-dir))))
    (cond
     ((string-prefix-p org-dir file-abs)
      (file-relative-name file-abs org-dir))
     ((string-prefix-p org-dir-true file-true)
      (file-relative-name file-true org-dir-true))
     (t
      (abbreviate-file-name file-abs)))))

(defun dkj/pdf-read-places ()
  "Read the saved PDF places alist from `dkj/pdf-save-place-file'."
  (when (file-readable-p dkj/pdf-save-place-file)
    (condition-case nil
        (with-temp-buffer
          (insert-file-contents dkj/pdf-save-place-file)
          (read (current-buffer)))
      (error nil))))

(defun dkj/pdf-write-places (places)
  "Write PLACES alist to `dkj/pdf-save-place-file'."
  (make-directory (file-name-directory dkj/pdf-save-place-file) t)
  (let ((print-length nil)
        (print-level nil))
    (with-temp-file dkj/pdf-save-place-file
      (prin1 places (current-buffer))
      (insert "\n"))))

(defun dkj/pdf-save-place ()
  "Save the current PDF page to `dkj/pdf-save-place-file'."
  (when (and (derived-mode-p 'pdf-view-mode)
             dkj/pdf--place-restored
             buffer-file-name)
    (let ((page (pdf-view-current-page)))
      (when (and (integerp page) (> page 0))
        (let* ((key (dkj/pdf-place-key buffer-file-name))
               (places (dkj/pdf-read-places))
               (entry (assoc key places)))
          (unless (and entry (eql (cdr entry) page))
            (if entry
                (setcdr entry page)
              (push (cons key page) places))
            (dkj/pdf-write-places places)))))))

(defun dkj/pdf-restore-place ()
  "Restore the last-visited page for the current PDF from `dkj/pdf-save-place-file'."
  (when (and (derived-mode-p 'pdf-view-mode)
             buffer-file-name
             (not dkj/pdf--place-restored))
    (let* ((key (dkj/pdf-place-key buffer-file-name))
           (page (cdr (assoc key (dkj/pdf-read-places)))))
      (when (and (integerp page)
                 (> page 1)
                 (<= page (pdf-cache-number-of-pages)))
        (pdf-view-goto-page page)))
    (setq dkj/pdf--place-restored t)))

(defun dkj/pdf-annot-auto-save (_fn)
  "Auto-save the PDF buffer after an annotation is added, edited, or deleted."
  (when (and (derived-mode-p 'pdf-view-mode)
             buffer-file-name
             (file-writable-p buffer-file-name)
             (buffer-modified-p))
    (save-buffer)))

(defun dkj/pdf-view-image-size-unwrap-slice (orig-fn &optional displayed-p window page)
  "Unwrap `(slice ...)' display specs before `image-size' when DISPLAYED-P is nil.
Works around `pdf-tools' bug #339 so highlighting, region display, and annotation
lookup work while `pdf-view-auto-slice-minor-mode' or manual slicing is active."
  (if displayed-p
      (funcall orig-fn displayed-p window page)
    (let* ((display-prop
            (if (bound-and-true-p pdf-view-roll-minor-mode)
                (let* ((win (if (windowp window) window (selected-window)))
                       (pg (or page (pdf-view-current-page win))))
                  (unless (memq pg (image-mode-window-get 'displayed-pages win))
                    (pdf-view-display-page pg win))
                  (overlay-get (pdf-roll-page-overlay pg win) 'display))
              (if (windowp window)
                  (with-selected-window window (image-get-display-property))
                (image-get-display-property))))
           (image (cond
                   ((eq (car-safe display-prop) 'image) display-prop)
                   ((consp display-prop) (assoc 'image display-prop)))))
      (if image
          (image-size image t)
        (funcall orig-fn displayed-p window page)))))

(defun dkj/pdf-auto-slice-ensure ()
  "Ensure visible windows of this PDF buffer are sliced when auto-slice is on."
  (when (and (derived-mode-p 'pdf-view-mode)
             (bound-and-true-p pdf-view-auto-slice-minor-mode))
    (dolist (win (get-buffer-window-list nil nil t))
      (when (and (pdf-util-pdf-window-p win)
                 (not (pdf-view-current-slice win))
                 (integerp (pdf-view-current-page win)))
        (ignore-errors
          (pdf-view-set-slice-from-bounding-box win))))))

(defun dkj/pdf-toggle-auto-slice ()
  "Toggle `pdf-view-auto-slice-minor-mode' in the current PDF buffer."
  (interactive)
  (pdf-view-auto-slice-minor-mode 'toggle)
  (when pdf-view-auto-slice-minor-mode
    (dkj/pdf-auto-slice-ensure))
  (force-mode-line-update)
  (message "PDF auto-slice: %s"
           (if pdf-view-auto-slice-minor-mode "ON" "OFF")))

(defun dkj/pdf-view-setup ()
  "Configure progress tracking, auto-slice, and annotation auto-save for PDFs."
  (pdf-view-auto-slice-minor-mode 1)
  (dkj/pdf-restore-place)
  (add-hook 'pdf-view-after-change-page-hook #'dkj/pdf-save-place nil t)
  (add-hook 'kill-buffer-hook #'dkj/pdf-save-place nil t)
  (add-hook 'pdf-annot-modified-functions #'dkj/pdf-annot-auto-save 90 t)
  (add-hook 'window-configuration-change-hook #'dkj/pdf-auto-slice-ensure nil t)
  (dkj/pdf-auto-slice-ensure))

(defun dkj/pdf-scroll-up (&optional arg)
  "Scroll PDF down (forward) and persist reading progress."
  (interactive "P")
  (pdf-view-scroll-up-or-next-page arg)
  (dkj/pdf-save-place))

(defun dkj/pdf-scroll-down (&optional arg)
  "Scroll PDF up (backward) and persist reading progress."
  (interactive "P")
  (pdf-view-scroll-down-or-previous-page arg)
  (dkj/pdf-save-place))

(defcustom dkj/pdf-crop-rectangle-into-notes t
  "When non-nil, crop rectangular PDF highlights into PNG clips in `org-noter' notes."
  :type 'boolean
  :group 'pdf-view)

(defcustom dkj/pdf-crop-directory
  (expand-file-name "assets/images/pdf-clips" org-directory)
  "Directory where cropped PDF rectangle snapshots are saved."
  :type 'directory
  :group 'pdf-view)

(defcustom dkj/pdf-crop-dpi 150
  "DPI used by `pdftoppm' when cropping rectangular PDF panels/diagrams."
  :type 'integer
  :group 'pdf-view)

(defvar-local dkj/pdf-rectangle-mode nil
  "When non-nil, touch selection in `pdf-view-mode' draws rectangles instead of text.")

(defvar-local dkj/pdf--page-text-cache nil
  "Buffer-local alist caching (PAGE . HAS-TEXT-P) for image-only page detection.")

(defun dkj/pdf-page-has-text-p (&optional page)
  "Return non-nil if PDF PAGE (default current page) contains embedded text."
  (let* ((pg (or page (pdf-view-current-page)))
         (cached (assoc pg dkj/pdf--page-text-cache)))
    (if cached
        (cdr cached)
      (let* ((txt (condition-case nil
                      (pdf-info-gettext pg '(0 0 1 1))
                    (error "")))
             (has-text (and (stringp txt)
                            (not (string-empty-p (string-trim txt))))))
        (push (cons pg has-text) dkj/pdf--page-text-cache)
        has-text))))

(defun dkj/pdf-use-rectangle-p (&optional page)
  "Return non-nil if PAGE should use rectangle selection (manual or image-only)."
  (or dkj/pdf-rectangle-mode
      (not (dkj/pdf-page-has-text-p page))))

(defun dkj/pdf--maybe-reset-rectangle-mode (&rest _)
  "Auto-reset manual `dkj/pdf-rectangle-mode' back to text selection."
  (when dkj/pdf-rectangle-mode
    (setq dkj/pdf-rectangle-mode nil)
    (force-mode-line-update)))

(defun dkj/pdf-mouse-set-region-respect-rect-mode (orig-fn event &optional allow-extend-p rectangle-p selection-style)
  "Use rectangular selection for mouse drags when `dkj/pdf-use-rectangle-p' is non-nil."
  (funcall orig-fn event allow-extend-p
           (or rectangle-p (dkj/pdf-use-rectangle-p))
           selection-style))

(defun dkj/pdf-toggle-rectangle-mode ()
  "Toggle one-shot rectangular (image-clip) selection in the current PDF buffer.
Automatically resets back to text selection after the next highlight."
  (interactive)
  (setq dkj/pdf-rectangle-mode (not dkj/pdf-rectangle-mode))
  (pdf-view-deactivate-region)
  (force-mode-line-update)
  (message "PDF selection: %s"
           (if dkj/pdf-rectangle-mode
               "box (one-shot, auto-resets after highlight)"
             "text (auto-box on image-only pages)")))

(defun dkj/pdf-crop-region-to-png (pdf-file page edges &optional out-dir dpi)
  "Crop relative rectangle EDGES (X0 Y0 X1 Y1) on PAGE of PDF-FILE to a PNG.
Uses `pdftoppm' and returns the created PNG path, or nil on failure."
  (when (and pdf-file
             (file-exists-p pdf-file)
             (executable-find "pdftoppm")
             (listp edges)
             (= (length edges) 4))
    (let* ((dpi (or dpi dkj/pdf-crop-dpi))
           (out-dir (expand-file-name (or out-dir dkj/pdf-crop-directory)))
           (pagesize (pdf-info-pagesize page pdf-file))
           (full-w (* (car pagesize) (/ (float dpi) 72.0)))
           (full-h (* (cdr pagesize) (/ (float dpi) 72.0)))
           (x0 (min (nth 0 edges) (nth 2 edges)))
           (y0 (min (nth 1 edges) (nth 3 edges)))
           (x1 (max (nth 0 edges) (nth 2 edges)))
           (y1 (max (nth 1 edges) (nth 3 edges)))
           (px (max 0 (round (* x0 full-w))))
           (py (max 0 (round (* y0 full-h))))
           (pw (max 1 (round (* (- x1 x0) full-w))))
           (ph (max 1 (round (* (- y1 y0) full-h))))
           (slug (replace-regexp-in-string
                  "[^[:alnum:]_-]+" "-"
                  (downcase (file-name-base pdf-file))))
           (slug (substring slug 0 (min 40 (length slug))))
           (stamp (format-time-string "%Y%m%dT%H%M%S"))
           (base (expand-file-name
                  (format "%s--%s-p%d" stamp slug page)
                  out-dir))
           (prefix base)
           (suffix 2)
           (png-file (concat prefix ".png")))
      (make-directory out-dir t)
      (while (file-exists-p png-file)
        (setq prefix (format "%s-%d" base suffix)
              png-file (concat prefix ".png")
              suffix (1+ suffix)))
      (let ((base-args (list "-png" "-singlefile"
                             "-r" (number-to-string dpi)
                             "-f" (number-to-string page)
                             "-l" (number-to-string page)
                             "-x" (number-to-string px)
                             "-y" (number-to-string py)
                             "-W" (number-to-string pw)
                             "-H" (number-to-string ph)
                             (expand-file-name pdf-file)
                             prefix)))
        (when (or (zerop (apply #'call-process "pdftoppm" nil nil nil
                                "-hide-annotations" base-args))
                  (zerop (apply #'call-process "pdftoppm" nil nil nil
                                base-args)))
          (and (file-exists-p png-file) png-file))))))

(defun dkj/pdf-quick-highlight (&optional highlight-only)
  "Highlight the active PDF selection, clear the region, and save the PDF.
Inside an active `org-noter' session (unless HIGHLIGHT-ONLY prefix arg is
given), also capture the highlighted quote into the notes buffer without
prompting for a title."
  (interactive "P")
  (unless (pdf-view-active-region-p)
    (user-error "Select text or a region in the PDF first"))
  (if (and (not highlight-only)
           (bound-and-true-p org-noter--session)
           (fboundp 'org-noter-insert-note))
      (let ((org-noter-insert-note-no-questions t)
            (org-noter-highlight-selected-text t))
        (org-noter-insert-note))
    (pdf-annot-add-highlight-markup-annotation (pdf-view-active-region t))
    (when (and buffer-file-name (buffer-modified-p))
      (save-buffer))))

(defconst dkj/pdf--ignored-touch-prefixes
  '(mode-line tab-line nil vertical-line header-line tool-bar tab-bar
    left-fringe right-fringe left-margin right-margin
    right-divider bottom-divider)
  "Virtual area prefix symbols that Emacs emits before touch events near edges.")

(defun dkj/pdf--annot-near-posn (posn &optional pad)
  "Return a PDF annotation at POSN, falling back to a small touch tolerance PAD."
  (when (and (posnp posn)
             (windowp (posn-window posn))
             (posn-image posn))
    (or (pdf-annot-at-position posn)
        (with-selected-window (posn-window posn)
          (let* ((xy (posn-object-x-y posn))
                 (size (pdf-view-image-size))
                 (rx (/ (car xy) (float (car size))))
                 (ry (/ (cdr xy) (float (cdr size))))
                 (tol (or pad 0.015)))
            (cl-some
             (lambda (a)
               (and (cl-some
                     (lambda (e)
                       (and (>= rx (- (nth 0 e) tol))
                            (<= rx (+ (nth 2 e) tol))
                            (>= ry (- (nth 1 e) tol))
                            (<= ry (+ (nth 3 e) tol))))
                     (pdf-annot-get-display-edges a))
                    a))
             (pdf-annot-getannots (pdf-view-current-page))))))))

(defun dkj/pdf-delete-highlight ()
  "Prompt to tap or click a PDF highlight/annotation and delete it.
Works with both Android touchscreens (`touchscreen-begin') and mouse clicks."
  (interactive)
  (let* ((disable-inhibit-text-conversion t)
         (posn nil)
         (done nil))
    (while (not done)
      (let ((ev (read-event "Tap or click a highlight to delete (C-g to cancel)...")))
        (cond
         ((memq ev dkj/pdf--ignored-touch-prefixes)
          nil)
         ((eq (car-safe ev) 'touchscreen-begin)
          (let ((touch-id (caadr ev)))
            (setq posn (cdadr ev))
            ;; Consume the matching lift so releasing doesn't start a selection
            (let ((lifting t))
              (while lifting
                (let ((ev2 (read-event nil)))
                  (cond
                   ((and (eq (car-safe ev2) 'touchscreen-end)
                         (eq (caadr ev2) touch-id))
                    (setq lifting nil))
                   ((or (memq (car-safe ev2) '(touchscreen-update text-conversion))
                        (memq ev2 dkj/pdf--ignored-touch-prefixes))
                    nil)
                   (t
                    (setq lifting nil)))))))
          (setq done t))
         ((and (mouse-event-p ev)
               (equal (event-modifiers ev) '(down)))
          (setq posn (event-start ev))
          ;; Consume matching button release
          (read-event nil)
          (setq done t))
         ((mouse-event-p ev)
          (setq posn (event-start ev)
                done t))
         ((memq (car-safe ev) '(touchscreen-update touchscreen-end text-conversion
                                switch-frame focus-in focus-out mouse-movement))
          nil)
         (t
          (setq done t)))))
    (if (not posn)
        (message "Cancelled")
      (if-let* ((annot (dkj/pdf--annot-near-posn posn)))
          (progn
            (pdf-annot-delete annot)
            (when (and buffer-file-name (buffer-modified-p))
              (save-buffer))
            (message "Highlight deleted"))
        (message "No highlight at that position")))))

(defun dkj/pdf-exit-session ()
  "Save reading progress and annotations, then exit the current PDF session."
  (interactive)
  (when (derived-mode-p 'pdf-view-mode)
    (dkj/pdf-save-place)
    (when (and buffer-file-name (buffer-modified-p))
      (save-buffer)))
  (if (and (bound-and-true-p org-noter--session)
           (fboundp 'org-noter-kill-session))
      (progn
        (when-let* ((notes-buf (ignore-errors (org-noter--session-notes-buffer org-noter--session))))
          (when (buffer-live-p notes-buf)
            (with-current-buffer (or (buffer-base-buffer notes-buf) notes-buf)
              (when (and buffer-file-name (buffer-modified-p))
                (save-buffer)))))
        (org-noter-kill-session org-noter--session))
    (kill-current-buffer)))

(when (display-graphic-p)
  (use-package pdf-tools
    :ensure t
    :init
    (pdf-tools-install)))

(with-eval-after-load 'pdf-view
  (setq-default pdf-view-display-size 'fit-width)
  ;; Android Emacs already renders in physical pixels; enabling scaling there
  ;; oversamples 2x (4x pixels) and slows down live drag highlighting.
  (setq pdf-view-selection-style 'word
        pdf-view-use-scaling (not (eq system-type 'android)))
  (define-key pdf-view-mode-map (kbd "<volume-down>") #'dkj/pdf-scroll-up)
  (define-key pdf-view-mode-map (kbd "<volume-up>") #'dkj/pdf-scroll-down)
  (define-key pdf-view-mode-map (kbd "C-v") #'dkj/pdf-scroll-up)
  (define-key pdf-view-mode-map (kbd "M-v") #'dkj/pdf-scroll-down)
  (define-key pdf-view-mode-map (kbd "h") #'dkj/pdf-quick-highlight)
  (define-key pdf-view-mode-map (kbd "H") #'dkj/pdf-delete-highlight)
  (define-key pdf-view-mode-map (kbd "r") #'dkj/pdf-toggle-rectangle-mode)
  (define-key pdf-view-mode-map (kbd "s a") #'dkj/pdf-toggle-auto-slice)
  (advice-add 'pdf-view-image-size :around #'dkj/pdf-view-image-size-unwrap-slice)
  (advice-add 'pdf-view-mouse-set-region :around #'dkj/pdf-mouse-set-region-respect-rect-mode)
  (add-hook 'pdf-view-mode-hook #'dkj/pdf-view-setup))

(with-eval-after-load 'pdf-annot
  (advice-add 'pdf-annot-add-highlight-markup-annotation :after
              #'dkj/pdf--maybe-reset-rectangle-mode)
  (setq pdf-annot-activate-created-annotations nil
        pdf-annot-default-annotation-properties
        '((t (label . "David"))
          (text (icon . "Note") (color . "#ffe680"))
          (highlight (color . "#ffe680"))
          (underline (color . "#268bd2"))
          (squiggly (color . "#d33682"))
          (strike-out (color . "#dc322f")))))

;; Dedicated compact toolbar for PDFs.
;; `pdf-view-mode' sets buffer-local `image-scaling-factor' to 1 so PDF pages
;; aren't rescaled, which also shrinks `:scale default' toolbar icons on HiDPI
;; screens.  Resolve each button's icon using the global `image-scaling-factor'
;; instead so PDF toolbar buttons match the normal size.
(defun dkj/pdf-tool-bar-image (icon)
  "Return a toolbar image spec for ICON scaled by global `image-scaling-factor'."
  (let* ((base (eval (tool-bar--image-expression icon)))
         (scale (image-compute-scaling-factor
                 (default-value 'image-scaling-factor))))
    (when base
      (let ((copy (copy-sequence base)))
        (setcdr copy (plist-put (cdr copy) :scale scale))
        copy))))

(defvar dkj/pdf-view-mode-tool-bar-map nil
  "Custom compact tool bar map for `pdf-view-mode' with HiDPI-scaled icons.")

(setq dkj/pdf-view-mode-tool-bar-map
      (let ((map (make-sparse-keymap)))
        (dolist (spec '(("exit"      dkj/pdf-exit-session            pdf-quit-btn        "Save and exit PDF session"    "Exit")
                        ("last-page" dkj/pdf-scroll-down             pdf-scroll-down-btn "Previous page"                "Prev")
                        ("next-page" dkj/pdf-scroll-up               pdf-scroll-up-btn   "Next page"                    "Next")
                        ("index"     dkj/pdf-quick-highlight         pdf-highlight-btn   "Highlight selection"          "Mark")
                        ("delete"    dkj/pdf-delete-highlight        pdf-unhighlight-btn "Tap highlight to delete"      "Unmark")
                        ("copy"      dkj/pdf-toggle-rectangle-mode   pdf-rect-btn        "One-shot box/image highlight" "Box"   dkj/pdf-rectangle-mode)
                        ("cut"       dkj/pdf-toggle-auto-slice       pdf-slice-btn       "Toggle auto-slice margins"    "Slice" pdf-view-auto-slice-minor-mode)
                        ("zoom-in"   pdf-view-fit-width-to-window    pdf-fit-width-btn   "Fit page width"               "Fit")
                        ("home"      dkj/open-agenda-main-one-window pdf-agenda-btn      "Full screen agenda"           "Agenda")))
          (let ((icon (nth 0 spec))
                (fn (nth 1 spec))
                (key (nth 2 spec))
                (help (nth 3 spec))
                (label (nth 4 spec))
                (toggle (nth 5 spec)))
            (define-key-after map (vector key)
              `(menu-item ,label ,fn
                          :image (dkj/pdf-tool-bar-image ,icon)
                          :help ,help
                          :label ,label
                          ,@(when toggle
                              `(:button (:toggle . (bound-and-true-p ,toggle))))))))
        map))

(defun dkj/setup-tool-bar-for-pdf-view-mode ()
  "Enable the custom compact tool bar map in `pdf-view-mode'."
  (setq-local tool-bar-map dkj/pdf-view-mode-tool-bar-map))

(add-hook 'pdf-view-mode-hook #'dkj/setup-tool-bar-for-pdf-view-mode)

(defun dkj/nov-save ()
  (let ((identifier (cdr (assq 'identifier nov-metadata)))
        (index (if (integerp nov-documents-index)
                   nov-documents-index
                 0)))
    (nov-save-place identifier index (point))))

(defun dkj/nov-scroll-up (arg)
  (interactive "P")
  (nov-scroll-up arg)
  (dkj/nov-save))

(defun dkj/nov-scroll-down (arg)
  (interactive "P")
  (nov-scroll-down arg)
  (dkj/nov-save))

(use-package nov
  :ensure t
  :config
  (add-to-list 'auto-mode-alist '("\\.epub\\'" . nov-mode))
  (setq nov-save-place-file "~/org/nov-places")
  :bind
  (:map nov-mode-map
		("<volume-down>" . #'dkj/nov-scroll-up)
		("<volume-up>" . #'dkj/nov-scroll-down)
		("C-v" . #'dkj/nov-scroll-up)
		("M-v" . #'dkj/nov-scroll-down)
		("SPC" . #'dkj/nov-scroll-up)
		("DEL" . #'dkj/nov-scroll-down)))

(dkj/define-local-tool-bar nov-mode
						   ("exit" 'org-noter-kill-session 'quit-noter-btn map)
						   ("last-page" 'dkj/nov-scroll-down 'scroll-down-btn map)
						   ("next-page" 'dkj/nov-scroll-up 'scroll-up-btn map)
						   ("refresh" 'dkj/nov-render-document 'render-btn map))

(defun dkj/nov-render-document ()
  "Rerender document and restore old point"
  (interactive)
  (let ((p (point)))
	(nov-render-document)
	(goto-char p)
	(recenter (1- (max 1 scroll-margin)))))

(define-key nov-mode-map (kbd "g") #'dkj/nov-render-document)

(use-package olivetti)

;; Let Nov wrap text to the available window body.
(setq nov-text-width t)

(defun dkj/nov-unscaled-olivetti-width (original width)
  "Keep Nov's column width independent of text scaling."
  (if (derived-mode-p 'nov-mode)
      width
    (funcall original width)))

(advice-add 'olivetti-scale-width :around
            #'dkj/nov-unscaled-olivetti-width)

(defun dkj/nov-display-setup ()
  "Center Nov text in a column at most 40 base-font columns wide."
  (setq-local olivetti-style nil
              olivetti-minimum-body-width 1
              olivetti-body-width 60)
  (visual-line-mode 1)
  (olivetti-mode 1)
  (text-scale-increase 2))

(add-hook 'nov-mode-hook #'dkj/nov-display-setup)

(require 'cl-lib)
(require 'dom)
(require 'json)
(require 'nov)
(require 'seq)
(require 'url-util)

(defun dkj/epub--valid-image-file-p (file)
  "Return non-nil if FILE exists, is non-empty, and has a valid image header."
  (and file
       (file-exists-p file)
       (> (or (file-attribute-size (file-attributes file)) 0) 0)
       (image-type-from-file-header file)))

(defun dkj/epub--http-url-p (s)
  "Return non-nil if S is an HTTP(S) URL string."
  (and (stringp s)
       (string-match-p "\\`https?://" s)))

(defun dkj/epub--parse-srcset-url (srcset)
  "Extract the last (typically highest-resolution) HTTP(S) URL from SRCSET."
  (when (and (stringp srcset) (not (string-empty-p srcset)))
    (let* ((entries (split-string srcset "," t "[ \t\n\r]+"))
           (last-entry (car (last entries)))
           (url (car (split-string (or last-entry "") "[ \t\n\r]+" t))))
      (and (dkj/epub--http-url-p url) url))))

(defun dkj/epub--extract-data-attrs-url (data-attrs)
  "Extract the `src' URL from a JSON DATA-ATTRS attribute (e.g. Substack)."
  (when (and (stringp data-attrs) (not (string-empty-p data-attrs)))
    (condition-case nil
        (let* ((parsed (json-parse-string data-attrs :object-type 'alist))
               (src (alist-get 'src parsed)))
          (and (dkj/epub--http-url-p src) src))
      (error nil))))

(defun dkj/epub--find-external-url (img-node ancestors)
  "Find an external HTTP(S) URL for IMG-NODE given its DOM ANCESTORS."
  (or
   ;; 1. Direct lazy-loading attributes on <img>
   (seq-some (lambda (attr)
               (let ((val (dom-attr img-node attr)))
                 (and (dkj/epub--http-url-p val) val)))
             '(data-src data-original data-lazy-src data-orig-file src))
   ;; 2. JSON `data-attrs' on <img> (Substack / EinkBro)
   (dkj/epub--extract-data-attrs-url (dom-attr img-node 'data-attrs))
   ;; 3. `srcset' / `data-srcset' on <img>
   (dkj/epub--parse-srcset-url (dom-attr img-node 'srcset))
   (dkj/epub--parse-srcset-url (dom-attr img-node 'data-srcset))
   ;; 4. Sibling <source> inside an enclosing <picture>
   (seq-some (lambda (anc)
               (when (eq (dom-tag anc) 'picture)
                 (seq-some (lambda (child)
                             (when (eq (dom-tag child) 'source)
                               (or (dkj/epub--parse-srcset-url (dom-attr child 'srcset))
                                   (dkj/epub--parse-srcset-url (dom-attr child 'data-srcset))
                                   (let ((s (dom-attr child 'src)))
                                     (and (dkj/epub--http-url-p s) s)))))
                           (dom-children anc))))
             ancestors)
   ;; 5. Enclosing <a href="https://...">
   (seq-some (lambda (anc)
               (when (eq (dom-tag anc) 'a)
                 (let ((href (dom-attr anc 'href)))
                   (and (dkj/epub--http-url-p href) href))))
             ancestors)))

(defun dkj/epub--download-image (url dest-file)
  "Download URL and replace DEST-FILE if the downloaded payload is a valid image."
  (let ((tmp-file (make-temp-file "epub-img-")))
    (unwind-protect
        (let ((ok (if (executable-find "curl")
                      (zerop (call-process "curl" nil nil nil
                                           "-fsSL"
                                           "--connect-timeout" "10"
                                           "--max-time" "30"
                                           "-o" tmp-file url))
                    (condition-case nil
                        (progn (url-copy-file url tmp-file t) t)
                      (error nil)))))
          (when (and ok (dkj/epub--valid-image-file-p tmp-file))
            (make-directory (file-name-directory dest-file) t)
            (rename-file tmp-file dest-file t)
            t))
      (when (file-exists-p tmp-file)
        (delete-file tmp-file)))))

(defun dkj/epub--repack (work-dir epub-file)
  "Repack WORK-DIR into EPUB-FILE with an uncompressed leading `mimetype' entry."
  (let ((tmp-epub (concat (make-temp-name (expand-file-name "repack-" temporary-file-directory))
                          ".epub"))
        (default-directory (file-name-as-directory work-dir)))
    (unwind-protect
        (progn
          (when (file-exists-p "mimetype")
            (unless (zerop (call-process "zip" nil nil nil "-qX0" tmp-epub "mimetype"))
              (error "Failed to pack mimetype into %s" tmp-epub)))
          (unless (zerop (call-process "zip" nil nil nil "-qr9D" tmp-epub "." "-x" "mimetype"))
            (error "Failed to pack contents into %s" tmp-epub))
          (rename-file tmp-epub epub-file t))
      (when (file-exists-p tmp-epub)
        (delete-file tmp-epub)))))

(defun dkj/epub-validate-and-fix-images (&optional epub-file)
  "Validate images referenced in EPUB-FILE's HTML and download missing/empty ones.
When called interactively inside a `nov-mode' buffer (without a prefix arg),
operates on the current EPUB and refreshes the buffer."
  (interactive
   (list (if (and (derived-mode-p 'nov-mode)
                  (not current-prefix-arg)
                  (bound-and-true-p nov-file-name))
             nov-file-name
           (read-file-name "EPUB file: "
                           (when (file-directory-p "~/org/assets/texts/")
                             "~/org/assets/texts/")
                           nil t nil
                           (lambda (f)
                             (or (file-directory-p f)
                                 (string-match-p "\\.epub\\'" f)))))))
  (setq epub-file (expand-file-name epub-file))
  (let* ((in-nov-p (and (derived-mode-p 'nov-mode)
                        (bound-and-true-p nov-file-name)
                        (file-equal-p epub-file nov-file-name)
                        (bound-and-true-p nov-work-dir)
                        (file-directory-p nov-work-dir)))
         (work-dir (if in-nov-p
                       nov-work-dir
                     (make-temp-file "epub-fix-" t)))
         (valid-count 0)
         (fixed-count 0)
         (failed-count 0)
         (seen-files (make-hash-table :test #'equal)))
    (unwind-protect
        (progn
          (unless in-nov-p
            (unless (zerop (nov-unzip-epub work-dir epub-file))
              (error "Failed to unzip %s" epub-file)))
          (dolist (html-file (directory-files-recursively
                              work-dir "\\.\\(x?html?\\|xml\\)\\'"))
            (unless (string-match-p "/\\(?:container\\.xml\\|content\\.opf\\|toc\\.ncx\\)\\'"
                                    html-file)
              (let ((html-dir (file-name-directory html-file))
                    (dom (with-temp-buffer
                           (insert-file-contents html-file)
                           (libxml-parse-html-region (point-min) (point-max)))))
                (cl-labels
                    ((walk (node ancestors)
                       (when (consp node)
                         (when (eq (dom-tag node) 'img)
                           (let* ((src (dom-attr node 'src))
                                  (rel (and src
                                            (not (dkj/epub--http-url-p src))
                                            (car (nov-url-filename-and-target src))))
                                  (local-path (and rel
                                                   (not (string-empty-p rel))
                                                   (expand-file-name rel html-dir))))
                             (when (and local-path
                                        (not (gethash local-path seen-files)))
                               (puthash local-path t seen-files)
                               (if (dkj/epub--valid-image-file-p local-path)
                                   (cl-incf valid-count)
                                 (let ((ext-url (dkj/epub--find-external-url node ancestors)))
                                   (message "Downloading %s -> %s..."
                                            (or ext-url "<no external URL>")
                                            (file-name-nondirectory local-path))
                                   (if (and ext-url
                                            (dkj/epub--download-image ext-url local-path))
                                       (cl-incf fixed-count)
                                     (cl-incf failed-count)))))))
                         (let ((next-anc (cons node ancestors)))
                           (dolist (child (dom-children node))
                             (walk child next-anc))))))
                  (walk dom nil)))))
          (when (> fixed-count 0)
            (dkj/epub--repack work-dir epub-file)
            (when in-nov-p
              (clear-image-cache)
              (if (fboundp 'dkj/nov-render-document)
                  (dkj/nov-render-document)
                (nov-render-document))))
          (message "EPUB images (%s): %d valid, %d downloaded & fixed, %d failed"
                   (file-name-nondirectory epub-file)
                   valid-count fixed-count failed-count))
      (unless in-nov-p
        (when (file-directory-p work-dir)
          (delete-directory work-dir t))))))

(defun dkj/org-noter-pdf-get-selected-text (orig-fn mode)
  "Skip OCR/text extraction when highlighting a non-text rectangle in a PDF."
  (unless (and (eq mode 'pdf-view-mode)
               (bound-and-true-p pdf-view--have-rectangle-region))
    (funcall orig-fn mode)))

(defun dkj/org-noter-pdf-highlight-location (mode _precise-location)
  "Highlight the active PDF region, deactivate it, and auto-save the PDF.
When the selection is a rectangle (e.g. a comic panel or diagram) and
`dkj/pdf-crop-rectangle-into-notes' is non-nil, also crop the panel to a
PNG under `dkj/pdf-crop-directory' and embed an Org file link in the note."
  (when (and (memq mode '(doc-view-mode pdf-view-mode))
             (pdf-view-active-region-p))
    (let* ((rect-p (bound-and-true-p pdf-view--have-rectangle-region))
           (region (pdf-view-active-region t))
           (page (car region))
           (edges (cadr region))
           (pdf-file buffer-file-name)
           (session (bound-and-true-p org-noter--session))
           ;; Crop BEFORE adding/saving the highlight annotation so the panel
           ;; PNG is never tinted by the highlight overlay.
           (png (when (and rect-p
                           dkj/pdf-crop-rectangle-into-notes
                           session
                           edges)
                  (dkj/pdf-crop-region-to-png pdf-file page edges))))
      (let ((pdf-view--have-rectangle-region rect-p))
        (pdf-annot-add-highlight-markup-annotation region))
      (when (and pdf-file (buffer-modified-p))
        (save-buffer))
      (when png
        (let ((notes-buf (ignore-errors (org-noter--session-notes-buffer session))))
          (when (buffer-live-p notes-buf)
            (with-current-buffer notes-buf
              (let* ((base-buf (or (buffer-base-buffer) (current-buffer)))
                     (notes-dir (file-name-directory
                                 (or (buffer-file-name base-buf)
                                     (expand-file-name "consume.org" org-directory))))
                     (rel (if (string-prefix-p (file-name-as-directory notes-dir) png)
                              (file-relative-name png notes-dir)
                            (abbreviate-file-name png))))
                (let ((meta-end (save-excursion
                                  (org-back-to-heading t)
                                  (org-end-of-meta-data t)
                                  (point))))
                  (when (< (point) meta-end)
                    (goto-char meta-end)))
                (unless (bolp) (insert "\n"))
                (insert (format "[[file:%s]]\n" rel))
                (with-current-buffer base-buf
                  (when (and buffer-file-name (buffer-modified-p))
                    (save-buffer)))
                (when (bound-and-true-p org-inline-image-overlays)
                  (org-display-inline-images nil t))))))))))

(defface dkj/nov-noter-highlight-face
  '((t :background "#ffe680" :foreground "black"))
  "Face for rendering `org-noter' quotes highlighted in `nov-mode'."
  :group 'nov)

(defcustom dkj/nov-noter-notes-file
  (expand-file-name "consume.org" (or (bound-and-true-p org-directory) "~/org"))
  "Fallback Org notes file scanned for EPUB highlights outside an `org-noter' session."
  :type 'file
  :group 'nov)

(defun dkj/nov--parse-noter-page (value)
  "Parse an `org-noter' :NOTER_PAGE: VALUE for `nov-mode' into (CHAPTER . POS)."
  (let ((parsed (ignore-errors (car (read-from-string value)))))
    (cond
     ((integerp parsed) (cons parsed nil))
     ((and (consp parsed) (integerp (car parsed)))
      (cons (car parsed)
            (cond
             ((integerp (cdr parsed)) (cdr parsed))
             ((and (consp (cdr parsed)) (integerp (cadr parsed))) (cadr parsed))
             (t nil))))
     (t nil))))

(defun dkj/nov--collect-noter-quotes-in-region (beg end target-chapter)
  "Collect (APPROX-POS . QUOTE-TEXT) entries for TARGET-CHAPTER between BEG and END."
  (let ((case-fold-search t)
        quotes)
    (save-excursion
      (goto-char beg)
      (while (re-search-forward "^[ \t]*:NOTER_PAGE:[ \t]+\\(.+\\)$" end t)
        (let* ((page-info (dkj/nov--parse-noter-page (string-trim (match-string-no-properties 1))))
               (chapter (car page-info))
               (approx-pos (cdr page-info)))
          (when (eql chapter target-chapter)
            (let ((body-start (or (and (re-search-forward "^[ \t]*:END:[ \t]*$" end t)
                                       (line-beginning-position 2))
                                  (line-beginning-position 2)))
                  (body-end (save-excursion
                              (if (re-search-forward "^\\*+ " end t)
                                  (match-beginning 0)
                                end))))
              (save-excursion
                (goto-char body-start)
                (while (re-search-forward
                        "^[ \t]*#\\+begin_quote[ \t]*\n\\(\\(?:.\\|\n\\)*?\\)\n[ \t]*#\\+end_quote[ \t]*$"
                        body-end t)
                  (let ((text (string-trim (match-string-no-properties 1))))
                    (unless (string-empty-p text)
                      (push (cons approx-pos text) quotes))))
                (goto-char body-start)
                (while (re-search-forward "``\\([^\n]+?\\)''" body-end t)
                  (let ((text (string-trim (match-string-no-properties 1))))
                    (unless (string-empty-p text)
                      (push (cons approx-pos text) quotes))))))))))
    (nreverse quotes)))

(defun dkj/nov--collect-noter-quotes (epub-file chapter)
  "Return `org-noter' quotes for EPUB-FILE on CHAPTER.
Uses the active `org-noter' notes buffer when in a session, falling back to
`dkj/nov-noter-notes-file' when viewing the EPUB directly."
  (let ((session (bound-and-true-p org-noter--session)))
    (if (and session
             (fboundp 'org-noter--session-notes-buffer)
             (buffer-live-p (org-noter--session-notes-buffer session)))
        (with-current-buffer (org-noter--session-notes-buffer session)
          (dkj/nov--collect-noter-quotes-in-region (point-min) (point-max) chapter))
      (when (and epub-file
                 (file-exists-p epub-file)
                 dkj/nov-noter-notes-file
                 (file-exists-p dkj/nov-noter-notes-file))
        (let* ((target-true (file-truename epub-file))
               (target-base (file-name-nondirectory epub-file))
               (notes-file (expand-file-name dkj/nov-noter-notes-file))
               (notes-dir (file-name-directory notes-file))
               (visiting (find-buffer-visiting notes-file))
               (scan
                (lambda ()
                  (let ((case-fold-search t)
                        result)
                    (save-excursion
                      (save-restriction
                        (widen)
                        (goto-char (point-min))
                        (while (re-search-forward
                                "^[ \t]*:NOTER_DOCUMENT:[ \t]+\\(.+\\)$" nil t)
                          (let ((doc (string-trim (match-string-no-properties 1))))
                            (when (string= (file-name-nondirectory doc) target-base)
                              (let ((resolved (ignore-errors
                                                (file-truename (expand-file-name doc notes-dir)))))
                                (when (and resolved (string= resolved target-true))
                                  (save-excursion
                                    (when (re-search-backward "^\\(\\*+\\) " nil t)
                                      (let* ((lvl (length (match-string 1)))
                                             (root-beg (match-beginning 0))
                                             (root-end (save-excursion
                                                         (forward-line 1)
                                                         (if (re-search-forward
                                                              (format "^\\*\\{1,%d\\} " lvl)
                                                              nil t)
                                                             (match-beginning 0)
                                                           (point-max)))))
                                        (setq result
                                              (nconc result
                                                     (dkj/nov--collect-noter-quotes-in-region
                                                      root-beg root-end chapter)))))))))))))
                    result))))
          (if visiting
              (with-current-buffer visiting (funcall scan))
            (with-temp-buffer
              (insert-file-contents notes-file)
              (funcall scan))))))))

(defun dkj/nov--find-quote-span (quote-text &optional approx-pos)
  "Find (BEG . END) for QUOTE-TEXT in the current buffer, ignoring line-wrap diffs.
When multiple matches exist, pick the one closest to APPROX-POS."
  (let* ((tokens (split-string quote-text "[[:space:]]+" t))
         (count (length tokens))
         matches)
    (when (> count 0)
      (save-excursion
        (let ((case-fold-search nil))
          (if (<= count 80)
              (let ((rx (mapconcat #'regexp-quote tokens "[[:space:]]+")))
                (goto-char (point-min))
                (while (re-search-forward rx nil t)
                  (push (cons (match-beginning 0) (match-end 0)) matches)
                  (goto-char (1+ (match-beginning 0)))))
            (let* ((head-rx (mapconcat #'regexp-quote (seq-take tokens 20) "[[:space:]]+"))
                   (tail-rx (mapconcat #'regexp-quote (last tokens 20) "[[:space:]]+"))
                   (max-span (max 2000 (* 2 (length quote-text)))))
              (goto-char (point-min))
              (while (re-search-forward head-rx nil t)
                (let ((beg (match-beginning 0)))
                  (save-excursion
                    (when (re-search-forward tail-rx (min (point-max) (+ beg max-span)) t)
                      (push (cons beg (match-end 0)) matches)))
                  (goto-char (1+ beg)))))))))
    (setq matches (nreverse matches))
    (cond
     ((null matches) nil)
     ((or (null approx-pos) (null (cdr matches))) (car matches))
     (t (car (sort matches
                   (lambda (a b)
                     (< (abs (- (car a) approx-pos))
                        (abs (- (car b) approx-pos))))))))))

(defun dkj/nov-refresh-noter-highlights ()
  "Render `org-noter' quotes for the current EPUB chapter as yellow overlays."
  (interactive)
  (when (and (derived-mode-p 'nov-mode)
             (integerp (bound-and-true-p nov-documents-index)))
    (remove-overlays (point-min) (point-max) 'dkj/nov-noter-highlight t)
    (dolist (entry (dkj/nov--collect-noter-quotes
                    (bound-and-true-p nov-file-name)
                    nov-documents-index))
      (when-let* ((span (dkj/nov--find-quote-span (cdr entry) (car entry))))
        (let ((ov (make-overlay (car span) (cdr span))))
          (overlay-put ov 'face 'dkj/nov-noter-highlight-face)
          (overlay-put ov 'dkj/nov-noter-highlight t)
          (overlay-put ov 'priority 10))))))

(defun dkj/org-noter-nov-highlight-location (mode _highlight-location)
  "Render `org-noter' highlights in `nov-mode' right after inserting a note."
  (when (eq mode 'nov-mode)
    (deactivate-mark)
    (dkj/nov-refresh-noter-highlights)
    t))

(defun dkj/nov-refresh-noter-highlights-on-notes-save ()
  "Refresh EPUB highlight overlays when an active `org-noter' notes buffer is saved."
  (when (bound-and-true-p org-noter--session-list)
    (let ((saved-buf (current-buffer)))
      (dolist (session org-noter--session-list)
        (let* ((notes-buf (ignore-errors (org-noter--session-notes-buffer session)))
               (notes-base (and (buffer-live-p notes-buf)
                                (or (buffer-base-buffer notes-buf) notes-buf)))
               (doc-buf (ignore-errors (org-noter--session-doc-buffer session))))
          (when (and (eq notes-base saved-buf)
                     (buffer-live-p doc-buf))
            (with-current-buffer doc-buf
              (when (derived-mode-p 'nov-mode)
                (dkj/nov-refresh-noter-highlights)))))))))

(defun dkj/org-noter-nov-setup-highlights (mode)
  "Render existing `org-noter' highlights when a `nov-mode' session starts."
  (when (eq mode 'nov-mode)
    (dkj/nov-refresh-noter-highlights)))

(with-eval-after-load 'nov
  (add-hook 'nov-post-html-render-hook #'dkj/nov-refresh-noter-highlights))

(add-hook 'after-save-hook #'dkj/nov-refresh-noter-highlights-on-notes-save)

(defun dkj/org-noter-notes-org-src-setup ()
  "Keep `org-src' editing inside the `org-noter' notes window.
Avoids `reorganize-frame' deleting the dedicated document window."
  (setq-local org-src-window-setup 'current-window))

(defun dkj/org-noter-edit-buffer-org-src-setup ()
  "Propagate `current-window' setup to `org-src' edit buffers opened from `org-noter'.
Without this, `org-edit-src-exit' runs `org-src-switch-to-buffer' in the edit
buffer with the global `reorganize-frame' default and deletes the doc window."
  (when (and (not (eq org-src-window-setup 'switch-invisibly))
             (bound-and-true-p org-src--beg-marker))
    (let ((src-buf (marker-buffer org-src--beg-marker)))
      (when (and (buffer-live-p src-buf)
                 (buffer-local-value 'org-noter-notes-mode src-buf))
        (setq-local org-src-window-setup 'current-window)))))

(defun dkj/org-noter--setup-windows-return-nil (_)
  "Return nil from `org-noter--setup-windows' so `org-noter--get-doc-window'
falls through to its second `get-buffer-window' call instead of returning t."
  nil)

;; Keep `*Org Select*' (used by `org-insert-structure-template', `org-capture', etc.)
;; below the selected window in the current frame. Otherwise, in an `org-noter'
;; frame with a dedicated doc window and `split-width-threshold'/`split-height-threshold',
;; `display-buffer-pop-up-window' fails and `display-buffer-use-some-window' jumps
;; to another frame (e.g. `consume.org') and leaves you stranded there.
(add-to-list 'display-buffer-alist
             '("\\`\\*Org Select\\*\\'"
               (display-buffer-below-selected)
               (window-height . 0.4)))

(use-package org-noter
  :init
  ;; Skip djvu-read-mode since the `djvu' package isn't installed.
  (setq org-noter-supported-modes '(doc-view-mode pdf-view-mode nov-mode))
  :config
  (setq org-noter-highlight-selected-text t
        org-noter-max-short-selected-text-length 0
        org-noter-swap-window t)
  ;; God-mode-safe binding for titled note insertion (works alongside `i')
  (define-key org-noter-doc-mode-map (kbd "C-c C-n") #'org-noter-insert-note)
  (add-hook 'org-noter-notes-mode-hook #'dkj/org-noter-notes-org-src-setup)
  (with-eval-after-load 'org-src
    (add-hook 'org-src-mode-hook #'dkj/org-noter-edit-buffer-org-src-setup))
  (with-eval-after-load 'org-noter-core
    (advice-add 'org-noter--setup-windows :filter-return
                #'dkj/org-noter--setup-windows-return-nil))
  (with-eval-after-load 'org-noter-pdf
    (advice-add 'org-noter-pdf--highlight-location :override
                #'dkj/org-noter-pdf-highlight-location)
    (advice-add 'org-noter-pdf--get-selected-text :around
                #'dkj/org-noter-pdf-get-selected-text))
  (with-eval-after-load 'org-noter-nov
    (add-to-list 'org-noter--add-highlight-hook
                 #'dkj/org-noter-nov-highlight-location)
    (advice-add 'org-noter-nov--setup-handler :after
                #'dkj/org-noter-nov-setup-highlights)))

(defun dkj/mobile-org-noter ()
  "Call org-noter in a way that sets everything up perfectly for mobile device usage."
  (interactive)
  (require 'org-noter)
  (let* ((org-noter-notes-window-location 'vertical-split)
         (org-noter-doc-split-fraction '(0.2 . 0.8)))
    (when (equal major-mode 'org-agenda-mode)
      (org-agenda-switch-to))
    (org-noter)))

(use-package speed-type)

(use-package eat)

(use-package ghostel
  :ensure t)

;; temp ghostel TRAMP fix until TRAMP fixes itself
(defun dkj/ghostel--disable-tramp-direct-async (orig-fn &rest args)
  "Disable `tramp-direct-async-process-p' while spawning a ghostel process."
  (cl-letf (((symbol-function 'tramp-direct-async-process-p) #'ignore))
    (apply orig-fn args)))
(advice-add 'ghostel-create :around #'dkj/ghostel--disable-tramp-direct-async)
(advice-add 'ghostel-exec :around #'dkj/ghostel--disable-tramp-direct-async)

(defcustom dkj/ghostel-agy-executable "agy"
  "Executable name or path for the `agy' CLI."
  :type 'string
  :group 'ghostel)

(defcustom dkj/ghostel-agy-shpool-executable "shpool"
  "Executable name or path for `shpool'."
  :type 'string
  :group 'ghostel)

(defcustom dkj/ghostel-agy-task-prompt-prefix
  "This is a prompt for a task.
Your /goal is to implement the resolution of the task and create a commit.
I will take it from there.
This is not a conversational session, so I cannot respond to any questions you may have.
Before you start resolving the task, please read through thoroughly, research any unknowns, and list any assumptions you will be making going into the resolution.
When you create the commit message, include the below task description, in full, in the message in a collapsed section titled TASK DESCRIPTION.

Here is the task description:"
  "Prefix prepended to region or buffer text for `agy' task YOLO sessions.
Used by `dkj/ghostel-agy-send-buffer-task-yolo'."
  :type 'string
  :group 'ghostel)

(defcustom dkj/ghostel-agy-question-prompt-prefix
  "This is a prompt for learning.
Please act as my tutor.
Try to understand what I know about the topic and what I'm missing.
Guide me to answers following best known evidence on learning and retaining information.
Help me understand trade offs.
It's important that I understand *why* things are the way they are, not just what they are."
  "Prefix prepended to region or buffer text for `agy' question YOLO sessions.
Used by `dkj/ghostel-agy-send-buffer-question-yolo'."
  :type 'string
  :group 'ghostel)

(defun dkj/ghostel-agy--default-directory ()
  "Return the default directory for a new `agy' ghostel session.
Prefers the current project root if any, falling back to `default-directory'."
  (expand-file-name
   (or (when-let* ((proj (ignore-errors (project-current))))
         (project-root proj))
       default-directory)))

(defun dkj/ghostel-agy--send-buffer-text ()
  "Return trimmed text from the active region, or the visible buffer.
Signal a `user-error' if the selected text is empty."
  (let* ((region-active (use-region-p))
         (beg (if region-active (region-beginning) (point-min)))
         (end (if region-active (region-end) (point-max)))
         (text (string-trim (buffer-substring-no-properties beg end))))
    (when (string-empty-p text)
      (user-error (if region-active "Region is empty" "Buffer is empty")))
    text))

(defun dkj/ghostel-agy--default-session-name (directory)
  "Generate a unique `shpool' session name for DIRECTORY."
  (let* ((local-dir (directory-file-name (file-local-name directory)))
         (base (file-name-nondirectory local-dir))
         (sanitized (replace-regexp-in-string
                     "[^[:alnum:]._-]+" "-"
                     (if (string-empty-p base) "root" base)))
         (sanitized (string-trim sanitized "-+" "-+")))
    (format "agy-%s-%s"
            (if (or (string-empty-p sanitized)
                    (member sanitized '("." "..")))
                "root"
              sanitized)
            (format-time-string "%Y%m%d-%H%M%S"))))

(defun dkj/ghostel-agy--validate-session-name (name)
  "Validate and return trimmed `shpool' session NAME."
  (let ((trimmed (string-trim (or name ""))))
    (cond
     ((string-empty-p trimmed)
      (user-error "Session name cannot be empty"))
     ((member trimmed '("." ".."))
      (user-error "Session name cannot be `.' or `..'"))
     ((string-prefix-p "-" trimmed)
      (user-error "Session name cannot start with `-'"))
     ((string-match-p "[[:space:]/\\{\\}]" trimmed)
      (user-error "Session name cannot contain whitespace, `/', `{', or `}'"))
     (t trimmed))))

(defun dkj/ghostel-agy--read-send-buffer-args (&optional prompt-session)
  "Prompt for a directory, and a `shpool' session name if PROMPT-SESSION."
  (dkj/ghostel-agy--send-buffer-text)
  (let* ((dir (read-directory-name "Session directory: "
                                   (dkj/ghostel-agy--default-directory)
                                   nil t))
         (session (when prompt-session
                    (dkj/ghostel-agy--validate-session-name
                     (read-string "shpool session name: "
                                  (dkj/ghostel-agy--default-session-name dir))))))
    (list dir session)))

(defun dkj/ghostel-agy--posix-single-quote (str)
  "Return STR single-quoted for POSIX sh and `shpool' (`shell-words')."
  (concat "'" (replace-regexp-in-string "'" "'\\''" str t t) "'"))

(defun dkj/ghostel-agy--resolve-executable (program directory)
  "Resolve PROGRAM on DIRECTORY's host (local or TRAMP remote).
Returns the host-local executable path, or nil if not found."
  (let* ((default-directory directory)
         (remote (file-remote-p directory))
         (found (executable-find program remote)))
    (when found
      (file-local-name found))))

(defun dkj/ghostel-agy--build-shpool-cmd (local-prompt-file agy-program)
  "Build `shpool attach --cmd' to run AGY-PROGRAM with LOCAL-PROMPT-FILE.
Avoids `{' and `}' so `shpool' template parsing cannot fail or expand the
prompt, loads the user's login shell environment when supported, reads and
deletes LOCAL-PROMPT-FILE, and execs AGY-PROGRAM."
  (let* ((inner-script
          "p=$(cat -- \"$1\"); rm -f -- \"$1\"; exec \"$2\" --dangerously-skip-permissions --prompt-interactive=\"$p\"")
         (outer-script
          (concat
           "s=\"$SHELL\"; [ -x \"$s\" ] || s=/bin/sh; "
           "case \"$s\" in "
           "*/bash|*/zsh|*/sh|*/dash|*/ksh|*/ash) "
           "exec \"$s\" -l -c "
           (dkj/ghostel-agy--posix-single-quote inner-script)
           " _ \"$1\" \"$2\" ;; "
           "*) "
           inner-script
           " ;; esac")))
    (mapconcat #'dkj/ghostel-agy--posix-single-quote
               (list "/bin/sh" "-c" outer-script "_" local-prompt-file agy-program)
               " ")))

(defun dkj/ghostel-agy-send-buffer-yolo (&optional directory prefix session-name)
  "Start a Ghostel terminal running `agy --dangerously-skip-permissions'.
If the region is active, send its contents; otherwise send the visible buffer
as the initial interactive prompt via `--prompt-interactive'.
Starts the session in DIRECTORY, prompting with `read-directory-name' when
called interactively (defaulting to the current project or `default-directory').
When PREFIX is a non-empty string, prepend it to the sent text.
When `shpool' is available on the target host, launches `agy' inside a new
`shpool' session named SESSION-NAME (defaulting to an auto-generated unique
name); otherwise falls back to running `agy' directly in Ghostel.
When called interactively with a prefix argument, prompt for SESSION-NAME."
  (interactive
   (pcase-let ((`(,dir ,session)
                (dkj/ghostel-agy--read-send-buffer-args current-prefix-arg)))
     (list dir nil session)))
  (let ((region-active (use-region-p))
        (text (dkj/ghostel-agy--send-buffer-text))
        (origin (point-marker)))
    (when (and (stringp prefix)
               (not (string-empty-p (string-trim prefix))))
      (setq text (concat (string-trim-right prefix) "\n\n" text)))
    (when (> (string-bytes text) 120000)
      (user-error "Prompt is too large (%d bytes) for command-line argument"
                  (string-bytes text)))
    (require 'ghostel)
    (let* ((location (file-name-as-directory
                      (expand-file-name
                       (or directory (dkj/ghostel-agy--default-directory)))))
           (remote (file-remote-p location))
           (remote-suffix (if remote
                              (concat "@" (string-trim remote "/" ":"))
                            ""))
           (shpool-bin (dkj/ghostel-agy--resolve-executable
                        dkj/ghostel-agy-shpool-executable location))
           (agy-bin (or (dkj/ghostel-agy--resolve-executable
                         dkj/ghostel-agy-executable location)
                        dkj/ghostel-agy-executable))
           (resolved-session
            (when shpool-bin
              (if session-name
                  (dkj/ghostel-agy--validate-session-name session-name)
                (dkj/ghostel-agy--default-session-name location))))
           (dir-name (file-name-nondirectory
                      (directory-file-name (file-local-name location))))
           (base-name (if resolved-session
                          (format "*%s%s*"
                                  (if (string-prefix-p "agy" resolved-session)
                                      resolved-session
                                    (concat "agy:" resolved-session))
                                  remote-suffix)
                        (format "*agy:%s%s*"
                                (if (string-empty-p dir-name) "/" dir-name)
                                remote-suffix)))
           (buf (generate-new-buffer base-name))
           (prompt-file nil))
      (condition-case err
          (progn
            (unless shpool-bin
              (message "shpool not found; starting agy directly in ghostel"))
            (with-current-buffer buf
              (setq default-directory location)
              (ghostel-mode))
            (pop-to-buffer buf)
            (if shpool-bin
                (progn
                  (let ((default-directory location))
                    (setq prompt-file
                          (make-nearby-temp-file "ghostel-agy-prompt-" nil ".txt")))
                  (set-file-modes prompt-file #o600)
                  (let ((coding-system-for-write 'utf-8-unix))
                    (write-region text nil prompt-file nil 'silent))
                  (let ((shpool-cmd (dkj/ghostel-agy--build-shpool-cmd
                                     (file-local-name prompt-file)
                                     agy-bin)))
                    (ghostel-exec
                     buf shpool-bin
                     (list "attach" "--dir" "." "--cmd" shpool-cmd "--" resolved-session)
                     `((kind . exec)
                       (command . (,shpool-bin "attach" "-f" "--" ,resolved-session))))))
              (ghostel-exec
               buf agy-bin
               (list "--dangerously-skip-permissions"
                     (concat "--prompt-interactive=" text))
               `((kind . exec)
                 (command . (,agy-bin "--dangerously-skip-permissions")))))
            (when (and region-active (buffer-live-p (marker-buffer origin)))
              (with-current-buffer (marker-buffer origin)
                (deactivate-mark)))
            buf)
        ((error quit)
         (when (buffer-live-p buf)
           (kill-buffer buf))
         (when (and prompt-file (file-exists-p prompt-file))
           (ignore-errors (delete-file prompt-file)))
         (signal (car err) (cdr err)))))))

(defun dkj/ghostel-agy-send-buffer-task-yolo (&optional directory session-name)
  "Start a new YOLO `agy' Ghostel session with the task prompt prefix.
Calls `dkj/ghostel-agy-send-buffer-yolo' in DIRECTORY with
`dkj/ghostel-agy-task-prompt-prefix' prepended to the active region or buffer
contents.  When called interactively with a prefix argument, prompt for
SESSION-NAME."
  (interactive
   (dkj/ghostel-agy--read-send-buffer-args current-prefix-arg))
  (dkj/ghostel-agy-send-buffer-yolo
   directory
   dkj/ghostel-agy-task-prompt-prefix
   session-name))

(defun dkj/ghostel-agy-send-buffer-question-yolo (&optional directory session-name)
  "Start a new YOLO `agy' Ghostel session with the question prompt prefix.
Calls `dkj/ghostel-agy-send-buffer-yolo' in DIRECTORY with
`dkj/ghostel-agy-question-prompt-prefix' prepended to the active region or
buffer contents.  When called interactively with a prefix argument, prompt for
SESSION-NAME."
  (interactive
   (dkj/ghostel-agy--read-send-buffer-args current-prefix-arg))
  (dkj/ghostel-agy-send-buffer-yolo
   directory
   dkj/ghostel-agy-question-prompt-prefix
   session-name))

(define-key dkj-keys (kbd "C-d") #'dkj/ghostel-agy-send-buffer-question-yolo)
(define-key dkj-keys (kbd "C-o") #'dkj/ghostel-agy-send-buffer-task-yolo)

;; Make system notifications work from ghostel on macos and android
(use-package alert
      :ensure t
      :config
      (pcase system-type
        ('darwin
         (setq alert-default-style 'osx-notifier))
        ('android
         (if (fboundp 'android-notifications-notify)
             (progn
               (alert-define-style
                'android-notifications
                :title "Android Notifications"
                :notifier
                (lambda (info)
                  (android-notifications-notify
                   :title (or (plist-get info :title) "Emacs")
                   :body (or (plist-get info :message) "")
                   :urgency (pcase (plist-get info :severity)
                              ((or 'urgent 'high) 'critical)
                              ('moderate 'normal)
                              (_ 'low)))))
               (setq alert-default-style 'android-notifications))
           ;; Termux Emacs fallback (needs termux-api + Termux:API app)
           (setq alert-default-style 'termux)))))

(use-package ox-gfm)
(eval-after-load "org"
  '(require 'ox-gfm nil t))

(use-package gptel
  :config
  (setq gptel-model 'gpt-6-astra
		gptel-backend (gptel-make-openai-oauth "OpenAI-sub"))
  (setq gptel-default-mode 'org-mode)
  ;; Never ask for confirmation before running a tool call
  (setq gptel-confirm-tool-calls nil)
  ;; Always include the results of the tool call in the buffer output
  (setq gptel-include-tool-results t)
  :bind
  ("C-`" . dkj/gptel-send-buffer-with-point)
  ("C-M-`" . gptel-menu)
  ("<prior>" . gptel-menu)
  (:map dkj-keys
		("C-`" . gptel-send))
  :init
  (require 'gptel-context))

(defun dkj/gptel-add-indicator (&rest _)
  "Place a visual indicator where gptel will insert text."
  (let* ((pos (if (use-region-p) (region-end) (point)))
         (ov (make-overlay pos pos nil t t)))
    (overlay-put ov 'dkj-gptel-indicator t)
    (overlay-put ov 'after-string (propertize "orz" 'face 'warning))))

(defun dkj/gptel-remove-indicator (beg _end)
  "Remove the gptel visual indicator closest to the response."
  (let ((closest nil)
        (min-dist most-positive-fixnum))
    (dolist (ov (overlays-in (point-min) (point-max)))
      (when (overlay-get ov 'dkj-gptel-indicator)
        (let ((dist (abs (- beg (overlay-start ov)))))
          (when (< dist min-dist)
            (setq min-dist dist closest ov)))))
    (when closest (delete-overlay closest))))

(defun dkj/gptel-clear-indicators ()
  "Clear all stuck gptel indicators in the current buffer."
  (interactive)
  (remove-overlays nil nil 'dkj-gptel-indicator t))
(advice-add 'gptel-send :before #'dkj/gptel-add-indicator)
(add-hook 'gptel-post-response-functions #'dkj/gptel-remove-indicator)

(defun dkj/gptel-send-buffer-with-point (prompt)
  "Prompt in the minibuffer and send the current buffer content + point to gptel."
  (interactive "sPrompt: ")
  (let* ((orig-buf (current-buffer))
         (buf-name (buffer-name orig-buf))
         (pt (point))
         (line (line-number-at-pos pt))
         (col (current-column))
         (cursor-info (format "(Cursor at Line %d, Col %d in ~%s~)"
							  line col buf-name))
         ;; Target gptel chat buffer
         (gptel-buf (gptel "*G1*")))
	;; Context mgmt
	(with-current-buffer orig-buf
	  (if (use-region-p)
		  (gptel-add)
		(gptel-context-remove orig-buf)
		(gptel-add)))
	;; Prompt formatting
    (with-current-buffer gptel-buf
      (goto-char (point-max))
	  (let ((prefix (gptel-prompt-prefix-string)))
		(if (and prefix
				 (not (string-empty-p prefix))
				 (looking-back (concat (regexp-quote prefix) "[ \t\r\n]*") (point-min)))
			(progn
			  (re-search-backward (regexp-quote prefix) nil t)
			  (goto-char (match-end 0))
			  (delete-region (point) (point-max)))
		  (unless (bolp) (insert "\n"))
		  (insert prefix)))
	  (insert prompt "\n" cursor-info "\n\n")
      (gptel-send))
	(pop-to-buffer gptel-buf)))

(use-package gptel-agent
  :config
  (gptel-agent-update)
  ;; Default tools from gptel-agent
  (setq gptel-tools
		(list (gptel-get-tool "Read")
              (gptel-get-tool "Write")
			  (gptel-get-tool "Glob")
			  (gptel-get-tool "Grep")
			  (gptel-get-tool "Agent")
			  (gptel-get-tool "Skill")
			  (gptel-get-tool "WebSearch")
			  (gptel-get-tool "WebFetch"))))

(use-package eca
  :vc (:url "https://github.com/editor-code-assistant/eca-emacs" :rev :newest))

(use-package agent-shell
  :ensure t
  :custom
  (agent-shell-session-restore-verbosity 'full)
  (agent-shell-session-fork-restore-history t)
  (agent-shell-header-stype 'text)
  (agent-shell-show-config-icons nil)
  :config
  ;; `system-sleep' requires D-Bus/logind, which isn't available on Android.
  (when (eq system-type 'android)
    (setq agent-shell-inhibit-system-sleep nil))

  (define-minor-mode dkj/agent-shell-yolo-mode
    "Buffer-local minor mode that auto-approves all `agent-shell' permissions."
    :lighter " YOLO"
    (if dkj/agent-shell-yolo-mode
        (setq-local agent-shell-permission-responder-function
                    #'agent-shell-permission-allow-always)
      (kill-local-variable 'agent-shell-permission-responder-function)))

  (defun dkj/agent-shell-toggle-yolo ()
    "Toggle YOLO (auto-approve all permissions) for the current `agent-shell' session."
    (interactive)
    (let ((shell-buffer (or (and (derived-mode-p 'agent-shell-mode)
                                 (current-buffer))
                            (and (fboundp 'agent-shell-viewport--shell-buffer)
                                 (agent-shell-viewport--shell-buffer)))))
      (unless shell-buffer
        (user-error "Not in an agent-shell buffer"))
      (with-current-buffer shell-buffer
        (dkj/agent-shell-yolo-mode 'toggle)
        (message "agent-shell YOLO mode %s (%s)"
                 (if dkj/agent-shell-yolo-mode "enabled" "disabled")
                 (buffer-name shell-buffer)))))

  (defvar dkj/agent-shell-allowed-read-commands
    '("grep" "egrep" "fgrep" "rg" "ag"
      "git grep" "git status" "git diff" "git log"
      "ls" "cat" "head" "tail" "wc" "which" "file"
      "sort" "uniq" "cut" "true")
    "Read-only shell command prefixes auto-approved by `agent-shell'.")

  (defun dkj/agent-shell--strip-quoted-safe-chars (s)
    "Replace safely quoted substrings in S with placeholders.
Return nil if S has unbalanced quotes or command substitution inside
double quotes."
    (let ((i 0)
          (len (length s))
          (out (list))
          (ok t))
      (while (and ok (< i len))
        (let ((ch (aref s i)))
          (cond
           ;; Single-quoted string: everything is literal until the next '
           ((eq ch ?')
            (let ((end (string-search "'" s (1+ i))))
              (if end
                  (progn (push "''" out) (setq i (1+ end)))
                (setq ok nil))))
           ;; Double-quoted string: reject unescaped ` and $( / ${
           ((eq ch ?\")
            (let ((j (1+ i))
                  (closed nil))
              (while (and ok (not closed) (< j len))
                (let ((c (aref s j)))
                  (cond
                   ((eq c ?\\) (setq j (+ j 2)))
                   ((eq c ?\") (setq closed t) (setq j (1+ j)))
                   ((eq c ?`) (setq ok nil))
                   ((and (eq c ?$) (< (1+ j) len)
                         (memq (aref s (1+ j)) '(?\( ?{)))
                    (setq ok nil))
                   (t (setq j (1+ j))))))
              (if (and ok closed)
                  (progn (push "\"\"" out) (setq i j))
                (setq ok nil))))
           ;; Backslash-escaped non-newline character outside quotes
           ((and (eq ch ?\\) (< (1+ i) len)
                 (not (memq (aref s (1+ i)) '(?\n ?\r))))
            (push "X" out)
            (setq i (+ i 2)))
           (t
            (push (char-to-string ch) out)
            (setq i (1+ i))))))
      (when ok
        (apply #'concat (nreverse out)))))

  (defun dkj/agent-shell--allowed-prefix-p (segment)
    "Return non-nil if single command SEGMENT starts with an allowed read command."
    (let ((trimmed (string-trim segment)))
      (seq-some (lambda (prefix)
                  (string-match-p
                   (concat "\\`" (regexp-quote prefix) "\\(?:[ \t]\\|\\'\\)")
                   trimmed))
                dkj/agent-shell-allowed-read-commands)))

  (defun dkj/agent-shell--safe-read-command-p (cmd)
    "Return non-nil if shell command CMD is an allowlisted read command/pipeline."
    (when (stringp cmd)
      (when-let* ((scrubbed (dkj/agent-shell--strip-quoted-safe-chars
                             (string-trim cmd))))
        ;; Strip benign stderr redirects and trailing `|| true`
        (let* ((scrubbed (replace-regexp-in-string
                          "[ \t]+2>[ \t]*/dev/null\\b" "" scrubbed))
               (scrubbed (replace-regexp-in-string
                          "[ \t]+2>&1\\b" "" scrubbed))
               (scrubbed (replace-regexp-in-string
                          "[ \t]+||[ \t]+true\\'" "" scrubbed)))
          (and (not (string-match-p "[;&`$<>()\n\r]" scrubbed))
               (not (string-match-p "||" scrubbed))
               (let ((segments (split-string scrubbed "|" nil "[ \t]+")))
                 (and segments
                      (seq-every-p #'dkj/agent-shell--allowed-prefix-p
                                   segments))))))))

  (defun dkj/agent-shell-allow-reads-responder (permission)
    "Auto-approve read/search tool calls and allowlisted read-only shell commands."
    (let* ((tool-call (map-elt permission :tool-call))
           (kind (map-elt tool-call :kind))
           (cmd (or (map-elt tool-call :command)
                    (agent-shell--raw-input-command (map-elt tool-call :raw-input))
                    (map-elt tool-call :title))))
      (when (or (member kind '("read" "search"))
                (and (equal kind "execute")
                     (dkj/agent-shell--safe-read-command-p cmd)))
        (when-let* ((options (map-elt permission :options))
                    (choice (or (seq-find (lambda (opt)
                                            (equal (map-elt opt :kind) "allow_once"))
                                          options)
                                (seq-find (lambda (opt)
                                            (equal (map-elt opt :kind) "allow_always"))
                                          options))))
          (funcall (map-elt permission :respond)
                   (map-elt choice :option-id))
          t))))

  (setq agent-shell-permission-responder-function
        #'dkj/agent-shell-allow-reads-responder)

  (keymap-set agent-shell-mode-map "C-c C-y" #'dkj/agent-shell-toggle-yolo)
  (with-eval-after-load 'agent-shell-viewport
    (keymap-set agent-shell-viewport-view-mode-map "C-c C-y" #'dkj/agent-shell-toggle-yolo)
    (keymap-set agent-shell-viewport-edit-mode-map "C-c C-y" #'dkj/agent-shell-toggle-yolo)))

(connection-local-set-profile-variables
 'remote-direct-async-process
 '((tramp-direct-async-process . t)))

(connection-local-set-profiles
 '(:application tramp :machine "air")
 'remote-direct-async-process)

(add-to-list 'tramp-connection-properties
			 (list (regexp-quote "/ssh:davidjohnston@air:") "direct-async" t))

(use-package agent-shell-tramp
  :vc (:url "https://github.com/junyi-hou/agent-shell-tramp" :rev :newest)
  :after agent-shell
  :config
  (agent-shell-tramp-mode 1)

  (defun dkj/agent-shell-tramp--rewrite-markdown-url (url &optional wrap-file-uri)
    "Rewrite remote-local file URL for the current TRAMP `default-directory'.
When `default-directory' is remote (via TRAMP), prepend its remote prefix
to absolute paths, `~' paths, and `file://' / `file:' URIs so
`agent-shell-markdown' resolves them on the remote host instead of locally.
When WRAP-FILE-URI is non-nil, wrap TRAMP paths with `file://' so
`agent-shell-markdown--parse-local-link' preserves `:line' / `#L' suffixes
despite the colons in TRAMP prefixes."
    (if-let* (((stringp url))
              (remote (file-remote-p default-directory)))
        (cond
         ((string-prefix-p "file://" url)
          (let ((rest (substring url (length "file://"))))
            (if (and (not (file-remote-p rest))
                     (or (string-prefix-p "/" rest)
                         (string-prefix-p "~" rest)))
                (concat "file://" remote rest)
              url)))
         ((string-prefix-p "file:" url)
          (let ((rest (substring url (length "file:"))))
            (if (and (not (file-remote-p rest))
                     (or (string-prefix-p "/" rest)
                         (string-prefix-p "~" rest)))
                (concat (if wrap-file-uri "file://" "") remote rest)
              url)))
         ((file-remote-p url)
          (if wrap-file-uri
              (concat "file://" url)
            url))
         ((or (and (string-prefix-p "/" url)
                   (not (string-prefix-p "//" url)))
              (string-prefix-p "~" url))
          (concat (if wrap-file-uri "file://" "") remote url))
         (t url))
      url))

  (defun dkj/agent-shell-tramp--parse-local-link-advice (orig-fn url)
    "Resolve markdown file links relative to the TRAMP host when remote."
    (funcall orig-fn (dkj/agent-shell-tramp--rewrite-markdown-url url t)))

  (defun dkj/agent-shell-tramp--resolve-image-url-advice (orig-fn url &rest args)
    "Resolve markdown image/file preview paths relative to the TRAMP host."
    (apply orig-fn (dkj/agent-shell-tramp--rewrite-markdown-url url nil) args))

  (advice-add 'agent-shell-markdown--parse-local-link
              :around #'dkj/agent-shell-tramp--parse-local-link-advice)
  (advice-add 'agent-shell-markdown--resolve-image-url
              :around #'dkj/agent-shell-tramp--resolve-image-url-advice))

(use-package agent-shell-notifications
  :vc (:url "https://github.com/zackattackz/agent-shell-notifications"
       :rev :newest
       :ignored-files ("agent-shell-notifications-knockknock.el"
                       "agent-shell-notifications-tests.el"))
  :after agent-shell
  :hook
  (agent-shell-mode . agent-shell-notifications-mode)
  (agent-shell-viewport-edit-mode . agent-shell-notifications-viewport-edit-mode)
  (agent-shell-viewport-view-mode . agent-shell-notifications-viewport-view-mode)
  :init
  ;; Default backend is libnotify (D-Bus), so route through `alert' on macOS and Android
  ;; (already configured for osx-notifier / android-notifications).
  ;; Must be set before loading `agent-shell-notifications', which loads its provider at require time.
  (when (memq system-type '(darwin android))
    (setq agent-shell-notifications-provider nil
          agent-shell-notifications-send-function
          (lambda (plist)
            (require 'alert)
            (alert (or (plist-get plist :body) "")
                   :title (or (plist-get plist :title) "Agent-shell")
                   :severity 'moderate)
            nil)
          agent-shell-notifications-close-function #'ignore))
  :config
  (defun dkj/agent-shell-buffer-focused-p (shell-buffer)
    "Return non-nil if SHELL-BUFFER or its viewport is the focused buffer."
    (when (buffer-live-p shell-buffer)
      (let ((viewport (agent-shell-viewport--buffer
                       :shell-buffer shell-buffer
                       :existing-only t)))
        (seq-some
         (lambda (frame)
           (and (eq t (frame-focus-state frame))
                (let ((buf (window-buffer (frame-selected-window frame))))
                  (or (eq buf shell-buffer)
                      (and viewport (eq buf viewport))))))
         (frame-list)))))
  (setq agent-shell-notifications-idle-notifications nil
        agent-shell-notifications-shell-visible-function
        #'dkj/agent-shell-buffer-focused-p))

(defvar-keymap dkj/org-srs-review-keys-mode-map
  :doc "Keymap active while reviewing with `org-srs'.")

(define-minor-mode dkj/org-srs-review-keys-mode
  "Enable conditional `org-srs' review bindings in `org-mode'."
  :global t
  :keymap dkj/org-srs-review-keys-mode-map)

(defun dkj/org-srs-reviewing-filter (cmd)
  "Return CMD only while reviewing with `org-srs' in an `org-mode' buffer."
  (when (and (derived-mode-p 'org-mode)
             (fboundp 'org-srs-reviewing-p)
             (org-srs-reviewing-p))
    cmd))

(defun dkj/org-srs-bind-review-key (key cmd)
  "Bind KEY to CMD while reviewing with `org-srs', else fall through."
  (keymap-set dkj/org-srs-review-keys-mode-map key
              `(menu-item "" ,cmd :filter dkj/org-srs-reviewing-filter)))

(use-package org-srs
  :demand t
  :config
  (setq org-srs-schedule-bury-sibling-items-p t)
  (setq org-srs-review-order-new 'random
		org-srs-review-order-review 'random
		org-srs-review-order-new-review 'random
		org-srs-review-max-reviews-per-day 999
		org-srs-review-new-items-per-day 50
		org-srs-item-cloze-visibility t)
  ;; Speed up reviewing
  (setq org-srs-review-cache-p t)
  (dkj/org-srs-bind-review-key "C-c C-1"       #'org-srs-review-rate-good)
  (dkj/org-srs-bind-review-key "C-c C-2"       #'org-srs-review-rate-again)
  (dkj/org-srs-bind-review-key "C-c C-u"       #'org-srs-review-undo)
  (dkj/org-srs-bind-review-key "C-c C-q"       #'org-srs-review-quit)
  (dkj/org-srs-bind-review-key "C-c C-p"       #'org-srs-review-postpone)
  (dkj/org-srs-bind-review-key "<volume-up>"   #'org-srs-review-rate-good)
  (dkj/org-srs-bind-review-key "<volume-down>" #'org-srs-review-rate-again)
  (dkj/org-srs-review-keys-mode 1)
  :hook (org-mode . org-srs-embed-overlay-mode))

;; Enable the header without enabling the whole UI
(org-srs-ui-header-line-mode 1)

(defun dkj/create-card (prefix)
  "Turn an org node into a flashcard. Prefix makes it a reversible card."
  (interactive "P")
  (org-id-get-create)
  (if (equal prefix '(4))
	  (org-srs-item-new-interactively 'card-reversible)
	(org-srs-item-new-interactively 'card)))

(define-key dkj-keys (kbd "C-c") #'dkj/create-card)

(defun dkj/create-cloze ()
  (interactive)
  (org-id-get-create)
  (org-srs-item-cloze-dwim)
  (org-srs-item-cloze-update 2)) ;; Arg > 1 to update all clozes
(define-key dkj-keys (kbd "C-z") #'dkj/create-cloze)

(defun dkj/create-noter-vocab-card ()
  "Create a reversible `org-srs' vocab card from the current `org-noter' selection."
  (interactive)
  (if (derived-mode-p 'pdf-view-mode)
      (progn
        (unless (pdf-view-active-region-p)
          (user-error "Select text in the PDF before creating a vocab card"))
        (org-noter-insert-note)
        (let ((notes-win (org-noter--get-notes-window))
              (doc-win (org-noter--get-doc-window)))
          (when (window-live-p notes-win)
            (with-selected-window notes-win
              (dkj/create-card '(4))
              (save-buffer)))
          (when (window-live-p doc-win)
            (select-window doc-win))))
    (save-excursion
      (unless (region-active-p)
        (backward-word)
        (mark-word))
      (org-noter-insert-note)
      (other-window 1)
      (dkj/create-card '(4))
      (save-buffer)
      (other-window 1)
      (deactivate-mark))))
(define-key dkj-keys (kbd "C-v") #'dkj/create-noter-vocab-card)

(defun dkj/org-srs-review-all ()
  (interactive)
  (org-srs-review-start "~/org/"))

(with-eval-after-load 'org-srs-query
  (require 'cl-lib)
  (defun dkj/org-srs-query-directory-skip-stversions (orig-fn &rest args)
    "Skip Syncthing `.stversions' directories during `org-srs-query-directory'."
    (let ((orig-dfr (symbol-function 'directory-files-recursively))
          (wrapping nil))
      (cl-letf (((symbol-function 'directory-files-recursively)
                 (lambda (dir regexp &optional include-directories predicate follow-symlinks)
                   (if wrapping
                       (funcall orig-dfr dir regexp include-directories predicate follow-symlinks)
                     (let ((wrapping t))
                       (funcall orig-dfr
                                dir
                                regexp
                                include-directories
                                (lambda (subdir)
                                  (and (not (string-equal
                                             (file-name-nondirectory
                                              (directory-file-name subdir))
                                             ".stversions"))
                                       (cond
                                        ((functionp predicate) (funcall predicate subdir))
                                        ((eq predicate t) (file-readable-p subdir))
                                        (t t))))
                                follow-symlinks))))))
        (apply orig-fn args))))

  (advice-add 'org-srs-query-directory :around
              #'dkj/org-srs-query-directory-skip-stversions))

(defun dkj/org-srs-hook-fold-drawers (&rest _)
  (org-fold-hide-drawer-all))
(add-hook 'org-srs-item-before-review-hook #'dkj/org-srs-hook-fold-drawers)

(defun dkj/org-srs-breadcrumbs ()
  "Fetch the parent hierarchy of the current flashcard headline during reviews."
  (when (and (fboundp 'org-srs-reviewing-p) ; Safety check: is the package loaded?
             (org-srs-reviewing-p)       ; State check: are we reviewing?
			 (derived-mode-p 'org-mode))
    (let ((path (reverse (org-get-outline-path))))
      (if path
          (concat "* " (mapconcat 'identity path " < ") " 📂 ") ; Added a trailing space
        "TOP 📂"))))

;; Safely prepend the evaluation to the beginning of the global mode-line
(unless (member '(:eval (dkj/org-srs-breadcrumbs)) (default-value 'mode-line-format))
  (setq-default mode-line-format
                (cons '(:eval (dkj/org-srs-breadcrumbs))
                      (default-value 'mode-line-format))))

(with-eval-after-load 'org-srs-item
  (require 'org-fold)

  (defun dkj/srs-go-to-heading-including-hidden (&rest _)
    "Reach and reveal the actual card heading before narrowing."
    (org-back-to-heading-or-point-min t)
    (unless (org-before-first-heading-p)
      (org-fold-show-set-visibility 'ancestors-full)))

  (advice-add 'org-srs-item-narrow :before
              #'dkj/srs-go-to-heading-including-hidden))

(with-eval-after-load 'org-srs-item-card
  (defun my-org-srs-hide-mnemonic (&rest _)
    "Hide immediate-child Mnemonic subtrees during card questions."
    (save-excursion
      ;; Org-srs narrows the buffer to the entry being reviewed.
      (goto-char (point-min))
      (let ((child-level (1+ (or (org-current-level) 0))))
        (org-map-entries
         (lambda ()
           (when (and (= (org-current-level) child-level)
                      (string-equal-ignore-case
                       (org-get-heading t t t t)
                       "Mnemonic"))
             (let ((beg (point))
                   (end (save-excursion
                          (org-end-of-subtree t t)
                          (point))))
               (org-srs-item-card-put-ellipsis-overlay beg end))))
         nil nil))))

  (advice-add 'org-srs-item-card-hide
              :after #'my-org-srs-hide-mnemonic))

;; Local audio playback for Org links (`[[audio:assets/audio/foo.mp3][▶ Play]]')
;; and automatic playback/cleanup during `org-srs' reviews.
(require 'cl-lib)

(defvar dkj/org-audio--process nil
  "Currently playing background audio process, if any.")

(defun dkj/org-audio-stop (&rest _)
  "Stop any currently playing Org audio clip."
  (interactive)
  (when (and dkj/org-audio--process (process-live-p dkj/org-audio--process))
    (delete-process dkj/org-audio--process))
  (setq dkj/org-audio--process nil))

(defun dkj/org-audio--resolve-path (path)
  "Resolve PATH relative to current buffer's directory or `org-directory'."
  (let* ((clean (string-trim path))
         (base (or (and buffer-file-name (file-name-directory buffer-file-name))
                   (bound-and-true-p org-directory)
                   default-directory)))
    (expand-file-name clean base)))

(defun dkj/org-audio--player-command (file)
  "Return a command list to play FILE on the current platform."
  (let ((play-audio (or (executable-find "play-audio")
                        (let ((p "/data/data/com.termux/files/usr/bin/play-audio"))
                          (and (file-executable-p p) p)))))
    (cond
     (play-audio (list play-audio file))
     ((executable-find "afplay") (list "afplay" file))
     ((executable-find "mpv")    (list "mpv" "--no-video" "--really-quiet" file))
     ((executable-find "ffplay") (list "ffplay" "-nodisp" "-autoexit" "-loglevel" "quiet" file))
     (t (user-error "No audio player found (install play-audio, afplay, mpv, or ffplay)")))))

(defun dkj/org-audio-play (path &rest _)
  "Play local audio file at PATH asynchronously."
  (let ((file (dkj/org-audio--resolve-path path)))
    (unless (file-readable-p file)
      (user-error "Audio file not found: %s" file))
    (dkj/org-audio-stop)
    (setq dkj/org-audio--process
          (apply #'start-process "dkj-org-audio" nil
                 (dkj/org-audio--player-command file)))))

(with-eval-after-load 'ol
  (org-link-set-parameters "audio" :follow #'dkj/org-audio-play))

(defun dkj/org-srs--first-audio-in-region (beg end)
  "Return the first `[[audio:...]]' target between BEG and END, or nil."
  (when (and beg end (< beg end))
    (save-excursion
      (goto-char beg)
      (when (re-search-forward "\\[\\[audio:\\([^]]+\\)\\]" end t)
        (match-string-no-properties 1)))))

(defun dkj/org-srs--play-card-side (which &optional card-side)
  "Play audio on WHICH (:question or :answer) for a card reviewing CARD-SIDE."
  (when (fboundp 'org-srs-item-card-regions)
    (cl-multiple-value-bind (front back) (org-srs-item-card-regions)
      (let* ((q-reg (if (eq card-side 'front) back front))
             (a-reg (if (eq card-side 'front) front back))
             (reg   (if (eq which :question) q-reg a-reg))
             (path  (and reg (dkj/org-srs--first-audio-in-region (car reg) (cdr reg)))))
        (when path
          (dkj/org-audio-play path))))))

(defun dkj/org-srs-play-current-audio ()
  "Replay the first `audio:' link in the currently narrowed `org-srs' card."
  (interactive)
  (let ((path (dkj/org-srs--first-audio-in-region (point-min) (point-max))))
    (if path
        (dkj/org-audio-play path)
      (message "No audio link in current card"))))

(defun dkj/org-srs--audio-before-confirm (type &optional side &rest _)
  (when (eq type 'card)
    (dkj/org-srs--play-card-side :question (or side 'back))))

(defun dkj/org-srs--audio-after-confirm (type &optional side &rest _)
  (when (eq type 'card)
    (dkj/org-srs--play-card-side :answer (or side 'back))))

(with-eval-after-load 'org-srs
  (dkj/org-srs-bind-review-key "C-c C-a" #'dkj/org-srs-play-current-audio)
  (dkj/org-srs-bind-review-key "C-c C-s" #'dkj/org-audio-stop)
  (add-hook 'org-srs-item-before-review-hook  #'dkj/org-audio-stop)
  (add-hook 'org-srs-item-before-confirm-hook #'dkj/org-srs--audio-before-confirm)
  (add-hook 'org-srs-item-after-confirm-hook  #'dkj/org-srs--audio-after-confirm)
  (add-hook 'org-srs-review-continue-hook     #'dkj/org-audio-stop)
  (add-hook 'org-srs-review-finish-hook       #'dkj/org-audio-stop))

(use-package keyfreq)
(keyfreq-mode t)
(keyfreq-autosave-mode t)

(use-package vc-jj)

(use-package denote
  :config
  (setq denote-directory "~/org/"))

(defun dkj/god-terminal-active ()
  (equal overriding-terminal-local-map god-mode-isearch-map))

(defun dkj/quit-and-god ()
  "Combine keyboard-quit and activating god-mode into one key I can spam with abandon.
DWIM behavior comes from prot.
His commentary:
The generic `keyboard-quit' does not do the expected thing when
the minibuffer is open.  Whereas we want it to close the
minibuffer, even without explicitly focusing it.

The DWIM behaviour of this command is as follows:

- When the region is active, disable it.
- When a minibuffer is open, but not focused, close the minibuffer.
- When the Completions buffer is selected, close it.
- In every other case use the regular `keyboard-quit'."
  (interactive)
  (cond
   ((and (not (dkj/god-terminal-active)) isearch-mode)
	(god-mode-isearch-activate))
   ((not god-local-mode)
	(god-mode-all 1))
   (isearch-mode
	(isearch-abort))
   ((region-active-p)
    (keyboard-quit))
   ((derived-mode-p 'completion-list-mode)
    (delete-completion-window))
   ((> (minibuffer-depth) 0)
    (abort-recursive-edit))
   (t
    (keyboard-quit))))

(defun dkj/god-passthrough ()
  "Pass the next key through without god interpretation"
  (interactive)
  (god-local-mode-pause)
  (unwind-protect
	  (let ((keys (read-key-sequence-vector nil)))
		(setq last-command-event (aref keys (1- (length keys))))
		(call-interactively (key-binding keys)))
	(god-local-mode-resume)))

(use-package god-mode
  :bind
  ((";" . dkj/quit-and-god)
   ("C-;" . (lambda () (interactive) (insert ";"))))
  (:map god-local-mode-map
		("q" . dkj/god-passthrough)
		(";" . dkj/quit-and-god)
		;; Just use i to enter mortal-mode for now
		("i" . (lambda () (interactive) (god-mode-all -1))))
  (:map god-mode-isearch-map
		("i" . god-mode-isearch-disable)
		(";" . dkj/quit-and-god)
		("'" . avy-isearch))
  (:map org-agenda-mode-map
		(";" . dkj/quit-and-god)
		("L" . org-agenda-log-mode)
		("V" . org-agenda-view-mode-dispatch))
  (:map magit-status-mode-map
		("C" . magit-commit))
  (:map dired-mode-map
		("C-^" . dired-up-directory))
  (:map isearch-mode-map
		(";" . dkj/quit-and-god)
		("C-;" . (lambda () (interactive) (isearch-printing-char ?\;))))
  (:map c++-mode-map
		(";" . dkj/quit-and-god)
		("C-;" . (lambda (arg) (interactive "*P") (setq last-command-event ?\;) (c-electric-semi&comma arg))))
  :config
  (setq god-exempt-major-modes nil
		god-exempt-predicates nil
		god-mode-alist '((nil . "C-")
						 ("g" . "M-")
						 ("h" . "C-M-")))
  ;; Ensure god mode keymap gets priority over minor modes
  (setq minor-mode-map-alist
		(assq-delete-all 'god-local-mode minor-mode-map-alist))
  (defvar dkj/god-mode-emulation-alist
	(list (cons 'god-local-mode god-local-mode-map))
	"Alist for god mode.")
  (add-to-list 'emulation-mode-map-alists 'dkj/god-mode-emulation-alist)
  :init
  (require 'cc-mode)
  (require 'god-mode-isearch)
  (god-mode-all))

;; Visuals
(defun dkj/apply-god-mode-visuals ()
  "Highlight God mode without disturbing other face remappings."
  (if god-local-mode
      (progn
		(set-face-attribute
		 'mode-line-active nil
         :background "lightcoral" :foreground "white")
		(set-face-attribute
		 'mode-line-inactive nil
         :background "darkred" :foreground "white")
        (hl-line-mode 1)
		(setq cursor-type 'box))
    (progn
	  (dolist (frame (frame-list))
		(face-spec-recalc 'mode-line-active frame)
		(face-spec-recalc 'mode-line-inactive frame))
	  (hl-line-mode -1)
	  (setq cursor-type 'bar))))
(add-hook 'post-command-hook #'dkj/apply-god-mode-visuals)

(defun dkj/sync-god-text-conversion ()
  "Use raw keys in God mode, normal text conversion otherwise."
  (when (eq system-type 'android)
    (let ((style (if (bound-and-true-p god-local-mode) nil 'lambda)))
      (unless (eq overriding-text-conversion-style style)
        (setq overriding-text-conversion-style style)
        (set-text-conversion-style text-conversion-style)))))
(add-hook 'post-command-hook #'dkj/sync-god-text-conversion)

(defun dkj/semicolon-from-text-conversion ()
  "Turn the latest lone committed semicolon into God-mode entry."
  (when (and (eq system-type 'android)
             (not (bound-and-true-p god-local-mode))
             (eq (if (consp last-command-event)
                     (car last-command-event)
                   last-command-event)
                 'text-conversion))
    (pcase-let ((`(,buffer ,beg ,end ,text)
                 (car text-conversion-edits)))
      (when (and (eq buffer (current-buffer))
                 (equal text ";")
                 (marker-position beg)
                 (marker-position end)
                 (= (- end beg) 1)
                 (= (point) end)
                 (equal (buffer-substring-no-properties beg end) ";"))
        (delete-region beg end)
        (god-mode-all 1)
        (dkj/sync-god-text-conversion)))))
(add-hook 'post-command-hook #'dkj/semicolon-from-text-conversion)

(mapc
 (lambda (chr)
   (define-key god-local-mode-map
			   (vector chr)
			   (lambda ()
				 (interactive)
				 ;; If in a text-ish mode, exit god and insert
		         (if (or (derived-mode-p 'text-mode)
						 (derived-mode-p 'prog-mode))
					 (progn
					   (god-mode-all -1)
					   (insert chr))
				   ;; If in a non-text-ish mode, pass through to the binding without C-
				   (let ((emulation-mode-map-alists (delq 'dkj/god-mode-emulation-alist emulation-mode-map-alists))
						 (underlying-cmd (key-binding (vector chr))))
					 (when (commandp underlying-cmd)
					   (call-interactively underlying-cmd)))))))
 "1234567890ABCDEFGHIJKLMNOPQRSTUVWXYZ(){}[]-:")

(use-package org-timegrid
  :vc (:url "https://github.com/Gleek/org-timegrid" :rev :newest)
  :demand t
  :bind (:map dkj-keys ("C-f" . (lambda () (interactive) (org-timegrid-week) (delete-other-windows))))
  :init
  ;; The symbol `agenda' means: read events from `org-agenda-files'.
  (setq org-timegrid-org-files 'agenda
        ;; Recommended compact scale; use 1.0 to match Emacs's default font.
        org-timegrid-default-zoom 0.7
        org-timegrid-org-capture-file
        (expand-file-name "inbox.org" org-directory)
        org-timegrid-org-capture-template
        '(:target file
				  :template "* %{title}\n%{time-range}\n%?")
        ;; Save Org buffers immediately after edits made in the calendar.
        org-timegrid-org-auto-save t
        ;; Set this to nil if repeating entries should be hidden.
        org-timegrid-org-show-repeaters t
        ;; The first matching tag supplies an event's colour.
        org-timegrid-org-tag-color-alist
        '(("work"     . indigo)
          ("home"  . yellow)))
  :config
  (require 'org-timegrid-org))

;; This is part of the same package. It adds a read-only day strip to Org
;; Agenda; pressing RET on the strip opens the editable week view.
(use-package org-timegrid-agenda
  :ensure nil
  :after org-agenda
  :demand t
  :init
  ;; nil inserts the strip at the top. To place it after a particular custom
  ;; agenda block, use a regexp matching that block's heading instead.
  (setq org-timegrid-agenda-insert-after nil
        org-timegrid-agenda-separator t
        org-timegrid-agenda-minutes-before 300
        org-timegrid-agenda-minutes-after 300))

(setq user-full-name "David Johnston"
      user-mail-address "dvdjoh@gmail.com"
      send-mail-function #'sendmail-send-it
      message-send-mail-function #'message-send-mail-with-sendmail
      sendmail-program "gmi"
      message-sendmail-extra-arguments '("send" "--quiet" "-t" "-C" "~/.mail/dvdjoh.gmail")
      message-sendmail-envelope-from 'header)

(defun dkj/notmuch-sync ()
  "Sync Gmail via lieer (`gmi sync') asynchronously and refresh notmuch."
  (interactive)
  (let ((buf (get-buffer-create "*gmi-sync*")))
    (with-current-buffer buf
      (let ((inhibit-read-only t))
        (erase-buffer)))
    (message "Syncing mail with gmi...")
    (make-process
     :name "gmi-sync"
     :buffer buf
     :command (list "gmi" "sync" "-C" (expand-file-name "~/.mail/dvdjoh.gmail"))
     :sentinel
     (lambda (proc _event)
       (when (memq (process-status proc) '(exit signal))
         (if (= (process-exit-status proc) 0)
             (progn
               (when (fboundp 'notmuch-refresh-all-buffers)
                 (notmuch-refresh-all-buffers))
               (message "Mail sync complete."))
           (message "Mail sync failed (exit %d); see *gmi-sync* buffer."
                    (process-exit-status proc))))))))

(use-package notmuch
  :commands (notmuch notmuch-search notmuch-mua-new-mail)
  :custom
  (notmuch-fcc-dirs nil)
  (notmuch-search-oldest-first nil)
  (notmuch-show-logo nil)
  :bind
  (:map notmuch-hello-mode-map
        ("G" . dkj/notmuch-sync)
   :map notmuch-search-mode-map
        ("G" . dkj/notmuch-sync)))

(when (eq system-type 'android)
  ;; tool bar is cool and should be on bottom
  (tool-bar-mode 1)
  (setopt tool-bar-position 'bottom)
  ;; bigger font
  (dkj/font-height 180)
  ;; better font
  (set-face-attribute 'default nil
                    :family "JetBrainsMonoNL Nerd Font")
  ;; always display keyboard
  (setq touch-screen-display-keyboard t)
  ;; extra light and dark themes for eink
  ;; (setq dkj/theme-light 'modus-operandi)
  ;; (setq dkj/theme-dark 'modus-vivendi)
  (load-theme dkj/theme-light t)
  ;; dont blink cursor (particularly for eink)
  (setq-default blink-cursor-mode nil)
  ;; split below for smaller screen
  (defun dkj/agenda-split ()
	(split-window-below))
  ;; special bindings
  (global-set-key (kbd "<volume-down>") #'scroll-up-command)
  (global-set-key (kbd "<volume-up>") #'scroll-down-command)
  (setq org-agenda-prefix-format
		'((agenda . "%?-12t%?|e % s")
		  (todo . "%?|e ")
		  (tags . "%?|e ")
		  (search . "%-12:c %?|e ")))
  ;; space is at a premium so don't show the whole grid
  (setq org-agenda-use-time-grid nil)
  (setq-default mode-line-buffer-identification `(-12 . ,(propertized-buffer-identification "%b")))
  (setq ispell-program-name (executable-find "hunspell")
		ispell-personal-dictionary "~/org/personal-dict")
  (setq org-capture-templates
		(quote (("t" "Todo" entry (file "~/org/inbox.org")
				 "* TODO %?\n%U\n" :clock-in t :clock-resume t)
				("m" "Meeting" entry (file+olp+datetree "~/org/meetings.org")
				 "* TODO %? :MEETING:\n%U\n" :clock-in t :clock-resume t)
				("j" "Journal" entry (file+olp+datetree "~/org/journal.org")
				 "* %? :JOURNAL:\n%U\n" :clock-in t :clock-resume t)))))

;; Offline dictionary
(use-package quick-sdcv
  :bind
  ("M-#" . quick-sdcv-search-at-point)
  (:map quick-sdcv-mode-map
		("q" . quit-window)
		("<tab>" . outline-toggle-children)
		("C-i" . outline-toggle-children))
  :hook
  (quick-sdcv-mode . goto-address-mode)
  :config
  (add-to-list 'display-buffer-alist
			   '("\\*sdcv"
				 (display-buffer-reuse-window display-buffer-at-bottom)
				 (window-height . 0.5)))
  (defun dkj/quick-sdcv-clean-html (orig-fun &rest args)
	"Run sdcv function and format html with pandoc"
	(apply orig-fun args)
	(let ((buf (get-buffer "*sdcv*")))
	  (when (and buf (get-buffer-window buf))
		(with-current-buffer buf
		  (let ((inhibit-read-only t))
			(shell-command-on-region (point-min) (point-max)
									 "pandoc -f html -t plain"
									 (current-buffer) t)
			(deactivate-mark))))))
  (advice-add #'quick-sdcv-search-at-point :around #'dkj/quick-sdcv-clean-html)
  (advice-add #'quick-sdcv-search-input :around #'dkj/quick-sdcv-clean-html)
  :custom
  (quick-sdcv-fold-on-search t))

(use-package olivetti
  :hook
  (quick-sdcv-mode . olivetti-mode))

  ;;; Android touch selection for pdf-tools.
  ;; Two-tap range selection (tap start word -> tap end word) plus
  ;; drag-on-release (zero mid-drag PNG renders, ideal for Android / e-ink).

(defcustom dkj/pdf-touch-drag-threshold 12
  "Minimum pixel movement to treat a touch gesture as a drag instead of a tap."
  :type 'integer
  :group 'pdf-view)

(defcustom dkj/pdf-touch-cancel-radius 25
  "Pixel radius around the first-tap anchor where a second tap cancels selection."
  :type 'integer
  :group 'pdf-view)

(defvar-local dkj/pdf-touch--anchor nil
  "Pending first-tap anchor as (PAGE . (X . Y)) in image pixels, or nil.")

(defun dkj/pdf-touch--clear-anchor (&rest _)
  "Clear any pending two-tap PDF selection anchor."
  (setq dkj/pdf-touch--anchor nil))

(defun dkj/pdf-touch--moved-p (begin end)
  "Return non-nil if pixel coordinate END moved past `dkj/pdf-touch-drag-threshold'."
  (or (> (abs (- (car end) (car begin))) dkj/pdf-touch-drag-threshold)
      (> (abs (- (cdr end) (cdr begin))) dkj/pdf-touch-drag-threshold)))

(defun dkj/pdf-touch--event-xy (posn window begin abs-begin)
  "Return image-relative (X . Y) for POSN in WINDOW, clamping near edges."
  (cond
   ((and (eq window (posn-window posn))
         (posn-image posn))
    (posn-object-x-y posn))
   ((and abs-begin (posn-x-y posn))
    (let* ((xy (posn-x-y posn))
           (size (pdf-view-image-size)))
      (cons (max 0 (min (car size) (+ (car begin) (- (car xy) (car abs-begin)))))
            (max 0 (min (cdr size) (+ (cdr begin) (- (cdr xy) (cdr abs-begin))))))))
   (t nil)))

(defun dkj/pdf-touch--select-span (page begin end style &optional rectangle-p)
  "Select and display a PDF text span or rectangle from pixel BEGIN to END on PAGE."
  (let* ((pixels (if rectangle-p
                     (list (min (car begin) (car end))
                           (min (cdr begin) (cdr end))
                           (max (car begin) (car end))
                           (max (cdr begin) (cdr end)))
                   (list (car begin) (cdr begin) (car end) (cdr end))))
         (region (pdf-util-scale-pixel-to-relative pixels)))
    (setq pdf-view--have-rectangle-region rectangle-p
          pdf-view-active-region (list page region))
    (pdf-view-display-region pdf-view-active-region rectangle-p style)
    (pdf-view--push-mark)
    region))

(defun dkj/pdf-touch-select-live (event)
  "Select PDF text or rectangles on touchscreens via two-tap or drag-on-release.
Automatically uses rectangle mode on image-only pages (like comics) or when
`dkj/pdf-rectangle-mode' is toggled on (`r'):
- Tap 1: marks start word (or Corner 1 in rectangle mode).
- Tap 2: extends selection to end word (or opposite corner in rectangle mode).
- Tap same spot again (or anywhere after a completed range): clears.
- Drag: tracks finger with zero mid-drag PNG renders, selecting on release."
  (interactive "e")
  (let* ((touch-id (caadr event))
         (start (cdadr event))
         (window (and start (posn-window start))))
    (when (and (windowp window) (posn-image start))
      (with-selected-window window
        (let* ((page (if pdf-view-roll-minor-mode
                         (/ (+ 3 (posn-point start)) 4)
                       (pdf-view-current-page)))
               (rect-p (dkj/pdf-use-rectangle-p page))
               (begin (posn-object-x-y start))
               (abs-begin (posn-x-y start))
               (style pdf-view-selection-style)
               (disable-inhibit-text-conversion t)
               (moved-p nil)
               (latest-end begin)
               (done nil))
          ;; Lightweight event loop: NO PNG rendering until finger lifts.
          (while (not done)
            (let ((ev (read-event nil)))
              (cond
               ((memq ev dkj/pdf--ignored-touch-prefixes)
                nil)
               ((eq (car-safe ev) 'touchscreen-update)
                (if-let* ((tool (assq touch-id (cadr ev))))
                    (when-let* ((posn (cdr tool))
                                (end (dkj/pdf-touch--event-xy posn window begin abs-begin)))
                      (setq latest-end end)
                      (when (dkj/pdf-touch--moved-p begin end)
                        (setq moved-p t)))
                  (setq done t)))
               ((eq (car-safe ev) 'touchscreen-end)
                (when (eq (caadr ev) touch-id)
                  (when-let* ((posn (cdadr ev))
                              (end (dkj/pdf-touch--event-xy posn window begin abs-begin)))
                    (setq latest-end end)
                    (when (dkj/pdf-touch--moved-p begin end)
                      (setq moved-p t)))
                  (setq done t)))
               ((memq (car-safe ev)
                      '(touchscreen-begin text-conversion switch-frame
                        focus-in focus-out mouse-movement))
                nil)
               (t
                (push ev unread-command-events)
                (setq done t)))))
          (cond
           ;; 1. Drag gesture -> single render on release
           (moved-p
            (setq dkj/pdf-touch--anchor nil)
            (dkj/pdf-touch--select-span page begin latest-end style rect-p))
           ;; 2. Second tap with an active anchor on the same page
           ((and dkj/pdf-touch--anchor
                 (eql (car dkj/pdf-touch--anchor) page))
            (let ((anchor-xy (cdr dkj/pdf-touch--anchor)))
              (setq dkj/pdf-touch--anchor nil)
              (if (and (<= (abs (- (car begin) (car anchor-xy))) dkj/pdf-touch-cancel-radius)
                       (<= (abs (- (cdr begin) (cdr anchor-xy))) dkj/pdf-touch-cancel-radius))
                  (pdf-view-deactivate-region)
                (dkj/pdf-touch--select-span page anchor-xy begin style rect-p))))
           ;; 3. Tap when a completed selection is already active -> clear it
           ((pdf-view-active-region-p)
            (setq dkj/pdf-touch--anchor nil)
            (pdf-view-deactivate-region))
           ;; 4. First tap -> highlight single word (or corner marker box in rectangle mode)
           (t
            (setq dkj/pdf-touch--anchor (cons page begin))
            (if rect-p
                (let* ((size (pdf-view-image-size))
                       (p0 (cons (max 0 (- (car begin) 8))
                                 (max 0 (- (cdr begin) 8))))
                       (p1 (cons (min (car size) (+ (car begin) 8))
                                 (min (cdr size) (+ (cdr begin) 8)))))
                  (dkj/pdf-touch--select-span page p0 p1 style t)
                  (message "Corner 1 set — tap opposite corner, then Mark/i"))
              (dkj/pdf-touch--select-span page begin begin style nil)
              (message "Start selected — tap end word, or h/i/C-t C-v")))))))))

(defun dkj/pdf-enable-live-touch-selection ()
  "Enable two-tap and drag-on-release touch selection in the current PDF buffer."
  (setq-local touch-screen-simple-mouse-conversion nil)
  (setq-local pdf-view-inhibit-hotspots t)
  (add-hook 'pdf-view-after-change-page-hook #'dkj/pdf-touch--clear-anchor nil t))

(with-eval-after-load 'pdf-view
  (define-key pdf-view-mode-map
              [touchscreen-begin]
              #'dkj/pdf-touch-select-live)
  (define-key pdf-view-mode-map [drag-mouse-1] nil)
  (advice-add 'pdf-view-deactivate-region :after #'dkj/pdf-touch--clear-anchor)
  (add-hook 'pdf-view-mode-hook
            #'dkj/pdf-enable-live-touch-selection))

(use-package emacs-android-widget
  :ensure nil
  :load-path "lisp/emacs-android-widget"
  :demand t
  :custom
  ((emacs-android-widget-context-lines-above 5))
  :config
  (emacs-android-widget-mode 1))

(let ((rary-dir (expand-file-name "~/.local/src/rary"))
      (toko-dir (expand-file-name "~/.local/src/toko.el"))
      (sqlite-shim-dir (expand-file-name "~/.local/src/toko-android-sqlite")))
  (when (and (file-directory-p rary-dir)
             (file-directory-p toko-dir))
    (add-to-list 'load-path rary-dir)
    (add-to-list 'load-path toko-dir)
    (when (and (eq system-type 'android)
               (file-directory-p sqlite-shim-dir))
      (add-to-list 'load-path sqlite-shim-dir)
      (require 'toko-android-sqlite)
      (with-eval-after-load 'rary
        (require 'rary-android)))
    (autoload 'toko "toko" "Open the Toko prompt board." t)
    (autoload 'toko-demo "toko-demo" "Open the Toko demo board." t)
    (autoload 'toko-capture "toko-capture" "Capture a card to Toko." t)
    (autoload 'toko-send-region "toko-capture" "Send region to a Toko agent." t)))

;; Load customize stuff
(setq custom-file (concat user-emacs-directory "custom.el"))
(when (file-exists-p custom-file)
  (load custom-file))

;; Load Google stuff if it exists
(setq googel (concat user-emacs-directory "google.el"))
(when (file-exists-p googel)
  (load googel))

;; Load non-Google stuff if it exists
(setq noogel (concat user-emacs-directory "noogle.el"))
(when (file-exists-p noogel)
  (load noogel))
