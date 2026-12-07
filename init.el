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

;; When I send mail from emacs, open the default mail client (because I haven't set up sending mail from emacs yet).
;; (setq send-mail-function 'mailclient-send-it)
(setq sendmail-program "gmi")
(setq message-sendmail-extra-arguments '("send" "--quiet" "-t" "-C" "~/.mail/dvdjoh.gmail"))
(setq notmuch-fcc-dirs nil)

;; Save minibuffer history across sessions
(savehist-mode 1)

;; Automatically pull changes to files from disk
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
(setq explicit-shell-file-name "/bin/bash")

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
  (define-key org-mode-map (kbd "C-<return>") #'org-insert-heading))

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
                               (if-let ((todo (get-text-property 0 'dkj-todo k)))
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
(add-function :after after-focus-change-function #'dkj/org-sync)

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
  (dkj/org-sync)
  (progn
	(if (equal major-mode 'org-agenda-mode) (delete-other-windows))
	(setq current-prefix-arg nil)
	(cond
	 ((equal prefix '(4)) (dkj/present-agenda-and-clocked))
	 ((equal prefix '(16)) (dkj/agenda-main-one-window))
	 (t (dkj/agenda-main-view)))))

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
(if (file-directory-p "~/Documents/projects/tracksaretracks/design/")
	(setq org-agenda-files '("~/org" "~/Documents/projects/tracksaretracks/design/"))
  (setq org-agenda-files '("~/org")))
(setq org-refile-targets '((nil :maxlevel . 9) (org-agenda-files :maxlevel . 9))
	  org-outline-path-complete-in-steps nil
	  org-refile-use-outline-path 'file
	  org-agenda-span 'day
	  org-agenda-tags-todo-honor-ignore-options t
	  org-agenda-compact-blocks t)

;; Open my custom agenda view
(setq org-agenda-custom-commands '(("n"
									"Today's agenda"
									((agenda "" ((org-deadline-warning-days 7)))
									 (todo "" ((org-agenda-files '("~/org/inbox.org"))
											   (org-agenda-overriding-header "== Inbox tasks ==")))
									 (todo "BLCK" ((org-agenda-overriding-header "== Blocked tasks ==")))
									 (tags-todo "-CONSUME/PROG" ((org-agenda-overriding-header "== TASKS in progress ==")))
									 (tags-todo "+CONSUME/PROG" ((org-agenda-overriding-header "== READING in progress ==")))))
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

(defun dkj/format-n-breadcrumbs (n)
  "Formats the first and last n-1 headers for an org item for my agenda."
  (let* ((breadcrumbs (when (derived-mode-p 'org-mode)
						(org-get-outline-path)))
		 (blength (length breadcrumbs))
		 (extra (if (> blength n) '(".") '()))
		 (first (cons (car breadcrumbs)
					  extra))
		 (n1 (max (- (min blength n) 1) 0))
		 (last-n (seq-subseq breadcrumbs
							 (- blength n1)
							 blength)))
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
  (define-key org-agenda-mode-map (kbd "h") #'org-revert-all-org-buffers))

(setq org-agenda-log-mode-items '(closed clock state))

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

(use-package org-noter
  :config
  (setq org-noter-highlight-selected-text t
		org-noter-max-short-selected-text-length 0
		org-noter-swap-window t))

(defun dkj/mobile-org-noter ()
  "Call org-noter in a way that sets everything up perfectly for mobile device usage."
  (interactive)
  (let* ((org-noter-notes-window-location 'vertical-split)
		 (org-noter-doc-split-fraction '(0.2 . 0.8)))
	(when (equal major-mode 'org-agenda-mode)
	  (org-agenda-switch-to))
	(org-noter)))

(use-package doc-view
  :bind
  (:map doc-view-mode-map
		("<volume-down>" . #'doc-view-scroll-up-or-next-page)
		("<volume-up>" .  #'doc-view-scroll-down-or-previous-page)))

(when (display-graphic-p)
  (use-package pdf-tools
	:ensure t
	:init
	(pdf-tools-install)))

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

(use-package speed-type)

(use-package eat)

(use-package ghostel
  :ensure t)

;; temp ghostel TRAMP fix until TRAMP fixes itself
(define-advice ghostel-create (:around (orig-fn &rest args) disable-tramp-direct-async)
  (cl-letf (((symbol-function 'tramp-direct-async-process-p) #'ignore))
    (apply orig-fn args)))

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
  (agent-shell-tramp-mode 1))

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
          agent-shell-notifications-close-function #'ignore)))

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
  (interactive)
  (save-excursion
	(unless (region-active-p)
	  (backward-word)
	  (mark-word))
	(org-noter-insert-note)
	(other-window 1)
	(dkj/create-card '(4))
	(save-buffer)
	(other-window 1)
	(deactivate-mark)))
(define-key dkj-keys (kbd "C-v") #'dkj/create-noter-vocab-card)

(defun dkj/org-srs-review-all ()
  (interactive)
  (org-srs-review-start "~/org/"))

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
  :bind (:map dkj-keys ("C-d" . (lambda () (interactive) (org-timegrid-week) (delete-other-windows))))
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
		'((agenda . "%?-12t% s")
		  (todo . "")
		  (tags . "")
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

(defun dkj/pdf-touch-selection-update (event state)
  "Update the live PDF selection from touchscreen EVENT."
  (let* ((touch-id (aref state 0))
         (window (aref state 1))
         (page (aref state 2))
         (begin (aref state 3))
         (style (aref state 4))
         (tool (assq touch-id (cadr event)))
         (posn (cdr-safe tool)))
    (when (and posn
               (eq window (posn-window posn))
               (posn-image posn))
      (let* ((end (posn-object-x-y posn))
             (pixels (list (car begin)
                           (cdr begin)
                           (car end)
                           (cdr end)))
             (region
              (pdf-util-scale-pixel-to-relative pixels)))
        (aset state 5 region)
        (with-selected-window window
          (setq pdf-view-active-region (list page region))
          (pdf-view-display-region
           pdf-view-active-region nil style))))))

(defun dkj/pdf-touch-select-live (event)
  "Select PDF text with a live touchscreen drag."
  (interactive "e")
  (let* ((start (cdadr event))
         (window (and start (posn-window start))))
    (when (and (windowp window) (posn-image start))
      (with-selected-window window
        (let* ((page
                (if pdf-view-roll-minor-mode
                    (/ (+ 3 (posn-point start)) 4)
                  (pdf-view-current-page)))
               (state
                (vector (caadr event)
                        window
                        page
                        (posn-object-x-y start)
                        pdf-view-selection-style
                        nil))
               (result
                (touch-screen-track-drag
                 event
                 #'dkj/pdf-touch-selection-update
                 state)))
          (if (and (eq result t) (aref state 5))
              (progn
                (setq pdf-view-active-region
                      (list page (aref state 5)))
                (pdf-view--push-mark))
            (pdf-view-deactivate-region)))))))

(defun dkj/pdf-enable-live-touch-selection ()
  "Enable live touch selection in the current PDF buffer."
  (setq-local touch-screen-simple-mouse-conversion nil)
  (setq-local pdf-view-inhibit-hotspots t))

(with-eval-after-load 'pdf-view
  (define-key pdf-view-mode-map
              [touchscreen-begin]
              #'dkj/pdf-touch-select-live)
  (define-key pdf-view-mode-map [drag-mouse-1] nil)
  (add-hook 'pdf-view-mode-hook
            #'dkj/pdf-enable-live-touch-selection))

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
