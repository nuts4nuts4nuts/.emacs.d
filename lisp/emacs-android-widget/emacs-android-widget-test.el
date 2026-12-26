;;; emacs-android-widget-test.el --- Tests for emacs-android-widget -*- lexical-binding: t; -*-

;; Copyright (C) 2026 David Johnston
;; SPDX-License-Identifier: GPL-3.0-or-later

;;; Commentary:

;; ERT test suite for `emacs-android-widget'.

;;; Code:

(require 'ert)
(require 'cl-lib)
(require 'json)
(require 'emacs-android-widget)

(defmacro eaw-test--with-clean-state (&rest body)
  "Run BODY with isolated widget registry, offsets, and server state."
  (declare (indent 0))
  `(let ((emacs-android-widget--registry (make-hash-table :test #'equal))
         (emacs-android-widget--up-offsets (make-hash-table :test #'equal))
         (emacs-android-widget--server nil)
         (emacs-android-widget--refresh-timer nil)
         (emacs-android-widget--idle-timer nil)
         (emacs-android-widget--pending-refresh-names nil)
         (emacs-android-widget--served-counter 0)
         (emacs-android-widget--event-clients nil)
         (emacs-android-widget--last-buffer-state nil)
         (emacs-android-widget--last-clock-state nil)
         (emacs-android-widget--closing nil)
         (emacs-android-widget-token nil)
         (emacs-android-widget-broadcast-program nil)
         (emacs-android-widget-auto-refresh-hooks nil))
     (unwind-protect
         (progn ,@body)
       (when emacs-android-widget-mode
         (emacs-android-widget-mode -1))
       (emacs-android-widget--stop-server))))

(defun eaw-test--http-request (port raw-request)
  "Send RAW-REQUEST over TCP to 127.0.0.1:PORT and return response string."
  (let* ((chunks nil)
         (closed nil)
         (proc (make-network-process
                :name "eaw-test-client"
                :host "127.0.0.1"
                :service port
                :family 'ipv4
                :coding 'binary
                :noquery t
                :filter (lambda (_p s) (push s chunks))
                :sentinel (lambda (_p _ev) (setq closed t)))))
    (unwind-protect
        (progn
          (process-send-string proc raw-request)
          (let ((deadline (+ (float-time) 3.0)))
            (while (and (not closed) (< (float-time) deadline))
              (accept-process-output nil 0.02)))
          (apply #'concat (nreverse chunks)))
      (when (process-live-p proc)
        (delete-process proc)))))

(defun eaw-test--parse-http-response (raw)
  "Parse RAW HTTP response into plist (:status :headers :body :json)."
  (let* ((sep (string-match "\r\n\r\n" raw))
         (head (and sep (substring raw 0 sep)))
         (body (and sep (decode-coding-string (substring raw (+ sep 4)) 'utf-8)))
         (lines (and head (split-string head "\r\n")))
         (status (car lines))
         (json-object-type 'alist)
         (json-array-type 'list)
         (json-key-type 'symbol)
         (parsed (when (and body (not (string-empty-p body)))
                   (ignore-errors (json-read-from-string body)))))
    (list :status status :headers (cdr lines) :body body :json parsed)))

;;; Unit Tests

(ert-deftest eaw-test-registry-define-list-undefine ()
  (eaw-test--with-clean-state
    (should (equal (emacs-android-widget-define 'beta :generator (lambda () "b")) "beta"))
    (should (equal (emacs-android-widget-define "alpha" :generator (lambda () "a")) "alpha"))
    (should (equal (emacs-android-widget-list-names) '("alpha" "beta")))
    (emacs-android-widget-undefine 'alpha)
    (should (equal (emacs-android-widget-list-names) '("beta")))))

(ert-deftest eaw-test-generate-token ()
  (let ((t1 (emacs-android-widget-generate-token))
        (t2 (emacs-android-widget-generate-token)))
    (should (string-match-p "\\`[0-9a-f]\\{32\\}\\'" t1))
    (should (string-match-p "\\`[0-9a-f]\\{32\\}\\'" t2))
    (should-not (equal t1 t2))))

(ert-deftest eaw-test-color-to-hex ()
  (should (equal (emacs-android-widget--color-to-hex "#12abef") "#12ABEF"))
  (should (equal (emacs-android-widget--color-to-hex "#0af") "#00AAFF"))
  (should (equal (emacs-android-widget--color-to-hex "#123456789abc") "#12569A"))
  (should (null (emacs-android-widget--color-to-hex "unspecified")))
  (should (null (emacs-android-widget--color-to-hex "unspecified-fg")))
  (should (null (emacs-android-widget--color-to-hex "none")))
  (should (null (emacs-android-widget--color-to-hex "")))
  (should (null (emacs-android-widget--color-to-hex nil))))

(ert-deftest eaw-test-merge-face-spec ()
  (let ((res (emacs-android-widget--merge-face-spec
              '((:foreground "#ff0000" :weight bold :underline unspecified)
                (:background "#00ff00" :slant italic :strike-through t))
              nil)))
    (should (equal (plist-get res :fg) "#ff0000"))
    (should (equal (plist-get res :bg) "#00ff00"))
    (should (eq (plist-get res :bold) t))
    (should (eq (plist-get res :italic) t))
    (should (null (plist-get res :underline)))
    (should (eq (plist-get res :strike) t)))
  (let ((res (emacs-android-widget--merge-face-spec
              '((foreground-color . "#112233")
                (background-color . "#445566"))
              nil)))
    (should (equal (plist-get res :fg) "#112233"))
    (should (equal (plist-get res :bg) "#445566"))))

(ert-deftest eaw-test-utf16-and-serialize-line ()
  (should (= (emacs-android-widget--utf16-len "abc") 3))
  (should (= (emacs-android-widget--utf16-len "😀") 2))
  (should (= (emacs-android-widget--utf16-len "a😀b") 4))
  (let* ((s (concat "😀"
                    (propertize "hi" 'face '(:foreground "#FF0000" :weight bold))))
         (line (emacs-android-widget--serialize-line s 7 t "#000000" "#FFFFFF"))
         (spans (alist-get 'spans line)))
    (should (= (alist-get 'line line) 7))
    (should (equal (alist-get 'text line) "😀hi"))
    (should (= (length spans) 1))
    (let ((sp (aref spans 0)))
      (should (= (alist-get 'start sp) 2))
      (should (= (alist-get 'end sp) 4))
      (should (equal (alist-get 'fg sp) "#FF0000"))
      (should (eq (alist-get 'bold sp) t))))
  ;; When include-colors is nil, color is omitted but bold is preserved.
  (let* ((s (propertize "hi" 'face '(:foreground "#FF0000" :weight bold)))
         (line (emacs-android-widget--serialize-line s 1 nil "#000000" "#FFFFFF"))
         (sp (aref (alist-get 'spans line) 0)))
    (should (null (alist-get 'fg sp)))
    (should (eq (alist-get 'bold sp) t)))
  ;; Truncation respects max-line-length.
  (let* ((emacs-android-widget-max-line-length 5)
         (line (emacs-android-widget--serialize-line "0123456789" 1 nil nil nil)))
    (should (equal (alist-get 'text line) "01234"))))

(ert-deftest eaw-test-should-preserve-colors ()
  (should (eq (emacs-android-widget--color-mode t "dark") 'exact))
  (should (null (emacs-android-widget--color-mode nil "dark")))
  (should (eq (emacs-android-widget--should-preserve-colors t "dark") t))
  (should (null (emacs-android-widget--should-preserve-colors nil "dark")))
  (cl-letf (((symbol-function 'emacs-android-widget--emacs-theme-polarity)
             (lambda () "dark")))
    (should (eq (emacs-android-widget--color-mode 'auto "dark") 'exact))
    (should (eq (emacs-android-widget--color-mode 'auto "light") 'adapt))
    (should (eq (emacs-android-widget--color-mode 'auto nil) 'exact))
    (should (emacs-android-widget--should-preserve-colors 'auto "dark"))
    (should (emacs-android-widget--should-preserve-colors 'auto "light"))
    (should (emacs-android-widget--should-preserve-colors 'auto nil))))

(ert-deftest eaw-test-color-adaptation-contrast ()
  (let ((dark-surf (apply #'emacs-android-widget--relative-luminance
                          (emacs-android-widget--hex-to-rgb "#1E2028")))
        (light-surf (apply #'emacs-android-widget--relative-luminance
                           (emacs-android-widget--hex-to-rgb "#EEF0F8"))))
    (dolist (hex '("#0000FF" "#228B22" "#FF0000" "#A020F0" "#B8860B"))
      (let* ((adapted (emacs-android-widget--adapt-color hex "dark"))
             (lum (apply #'emacs-android-widget--relative-luminance
                         (emacs-android-widget--hex-to-rgb adapted)))
             (cr (emacs-android-widget--contrast-ratio lum dark-surf)))
        (should (>= cr 4.5))))
    (dolist (hex '("#FFC0CB" "#98FB98" "#87CEFA" "#00FFFF" "#FFFF00"))
      (let* ((adapted (emacs-android-widget--adapt-color hex "light"))
             (lum (apply #'emacs-android-widget--relative-luminance
                         (emacs-android-widget--hex-to-rgb adapted)))
             (cr (emacs-android-widget--contrast-ratio lum light-surf)))
        (should (>= cr 4.5))))))

(ert-deftest eaw-test-org-mode-highlighting ()
  (require 'org)
  (eaw-test--with-clean-state
    (with-temp-buffer
      (insert "* TODO [#A] Important task :work:urgent:\n"
              "SCHEDULED: <2026-12-18 Fri>\n"
              "** DONE Finished item :home:\n"
              "- [ ] Check milk\n")
      (org-mode)
      (goto-char (point-min))
      (let* ((snap (emacs-android-widget-snapshot (buffer-name) "dark"))
             (lines (alist-get 'lines snap))
             (l1-spans (append (alist-get 'spans (aref lines 0)) nil))
             (l2-spans (append (alist-get 'spans (aref lines 1)) nil))
             (l3-spans (append (alist-get 'spans (aref lines 2)) nil))
             (l4-spans (append (alist-get 'spans (aref lines 3)) nil))
             (span-at (lambda (spans idx)
                        (cl-find-if (lambda (sp)
                                      (and (<= (alist-get 'start sp) idx)
                                           (< idx (alist-get 'end sp))))
                                    spans))))
        (should (= (alist-get 'fontSize snap) 14.5))
        (let ((todo-sp (funcall span-at l1-spans 2))
              (prio-sp (funcall span-at l1-spans 8))
              (head-sp (funcall span-at l1-spans 14))
              (tag-sp  (funcall span-at l1-spans 28)))
          (should (alist-get 'fg todo-sp))
          (should (eq (alist-get 'bold todo-sp) t))
          (should (alist-get 'fg prio-sp))
          (should (alist-get 'fg head-sp))
          (should (alist-get 'fg tag-sp))
          (should-not (equal (alist-get 'fg todo-sp) (alist-get 'fg head-sp)))
          (should-not (equal (alist-get 'fg tag-sp) (alist-get 'fg head-sp))))
        (should (alist-get 'fg (funcall span-at l2-spans 0)))
        (should (alist-get 'fg (funcall span-at l2-spans 12)))
        (let ((todo-fg (alist-get 'fg (funcall span-at l1-spans 2)))
              (done-fg (alist-get 'fg (funcall span-at l3-spans 3))))
          (should done-fg)
          (should-not (equal todo-fg done-fg)))
        (should (alist-get 'fg (funcall span-at l4-spans 2)))))))

(ert-deftest eaw-test-face-remapping-and-org-hide ()
  (with-temp-buffer
    (let ((face-remapping-alist '((org-level-1 (:foreground "#123456" :weight bold)))))
      (let* ((s (concat (propertize "*" 'face 'org-hide)
                        (propertize "* Heading" 'face 'org-level-1)))
             (line (emacs-android-widget--serialize-line s 1 'exact nil nil "dark"))
             (spans (alist-get 'spans line)))
        (should (= (length spans) 2))
        (should (equal (alist-get 'fg (aref spans 0)) "#424754"))
        (should (equal (alist-get 'fg (aref spans 1)) "#123456"))
        (should (eq (alist-get 'bold (aref spans 1)) t))))))

(ert-deftest eaw-test-narrowed-buffer-snapshot-and-tap ()
  (eaw-test--with-clean-state
    (let ((buf (generate-new-buffer " *eaw-narrow*"))
          (tapped nil))
      (unwind-protect
          (progn
            (with-current-buffer buf
              (insert "line1\nline2\nline3\nline4\nline5\n")
              (goto-char (point-min))
              (forward-line 2)
              (let ((beg (point)))
                (forward-line 2)
                (narrow-to-region beg (1- (point)))))
            (emacs-android-widget-define
             "narrow"
             :buffer buf
             :sync-position nil
             :on-tap (lambda (line text)
                       (setq tapped (cons line text))
                       '(:open-emacs nil)))
            (let* ((snap (emacs-android-widget-snapshot "narrow"))
                   (lines (alist-get 'lines snap)))
              (should (= (alist-get 'startLine snap) 3))
              (should (= (length lines) 2))
              (should (= (alist-get 'line (aref lines 0)) 3))
              (should (equal (alist-get 'text (aref lines 0)) "line3"))
              (should (= (alist-get 'line (aref lines 1)) 4))
              (should (equal (alist-get 'text (aref lines 1)) "line4")))
            (let ((resp (emacs-android-widget--handle-tap
                         '((widget . "narrow") (line . 4)))))
              (should (eq (alist-get 'ok resp) t))
              (should (eq (alist-get 'openEmacs resp) :json-false))
              (should (equal tapped '(4 . "line4")))))
        (kill-buffer buf)))))

(ert-deftest eaw-test-tap-actions-and-improper-return ()
  (eaw-test--with-clean-state
    (let ((action-ran nil))
      (emacs-android-widget-define
       "custom"
       :generator (lambda () "first\nsecond")
       :on-open (lambda () '(improper . cons))
       :on-tap (lambda (_line _text) '(improper . cons))
       :actions (list (list :id "ping"
                            :label "P"
                            :open-emacs nil
                            :handler (lambda ()
                                       (setq action-ran t)
                                       '(:open-emacs t)))))
      (let ((r1 (emacs-android-widget--handle-tap '((widget . "custom") (action . "ping")))))
        (should action-ran)
        (should (eq (alist-get 'openEmacs r1) t)))
      (let ((r2 (emacs-android-widget--handle-tap '((widget . "custom") (action . "open")))))
        (should (eq (alist-get 'openEmacs r2) t)))
      (let ((r3 (emacs-android-widget--handle-tap '((widget . "custom") (line . 2)))))
        (should (eq (alist-get 'openEmacs r3) t))))))

(ert-deftest eaw-test-scroll-up-action ()
  (eaw-test--with-clean-state
    (let ((buf (generate-new-buffer " *eaw-scroll*")))
      (unwind-protect
          (progn
            (with-current-buffer buf
              (dotimes (i 50)
                (insert (format "row-%d\n" (1+ i))))
              (goto-char (point-min))
              (forward-line 39))
            (emacs-android-widget-define "scroll" :buffer buf :sync-position t)
            (emacs-android-widget-define "scroll-exact"
              :buffer buf :sync-position t :context-lines-above 0)
            (let* ((snap1 (emacs-android-widget-snapshot "scroll"))
                   (actions1 (alist-get 'actions snap1)))
              (should (= (alist-get 'startLine snap1) 30))
              (should (cl-some (lambda (a) (equal (alist-get 'id a) "__scroll_up__"))
                               (append actions1 nil)))
              (should (= (alist-get 'startLine (emacs-android-widget-snapshot "scroll-exact")) 40)))
            (let* ((emacs-android-widget-page-up-lines 10)
                   (resp (emacs-android-widget--handle-tap
                          '((widget . "scroll") (action . "__scroll_up__"))))
                   (snap2 (alist-get 'snapshot resp)))
              (should (eq (alist-get 'openEmacs resp) :json-false))
              (should (= (alist-get 'startLine snap2) 20))))
        (kill-buffer buf)))))

(ert-deftest eaw-test-org-clock-header-and-goto ()
  (require 'org)
  (require 'org-clock)
  (eaw-test--with-clean-state
    (let ((emacs-android-widget-show-org-clock t))
      (unwind-protect
          (with-temp-buffer
            (org-mode)
            (insert "* TODO Ship org-clock header\n"
                    ":PROPERTIES:\n"
                    ":Effort: 1:00\n"
                    ":END:\n")
            (goto-char (point-min))
            (emacs-android-widget-define 'clock-demo :buffer (current-buffer))
            (emacs-android-widget-define 'clock-hidden :buffer (current-buffer) :show-clock nil)
            (emacs-android-widget-define 'clock-forced :buffer (current-buffer) :show-clock t)
            (should-not (alist-get 'orgClock (emacs-android-widget-snapshot "clock-demo" "dark")))
            (org-clock-in)
            (let* ((snap (emacs-android-widget-snapshot "clock-demo" "dark"))
                   (clk (alist-get 'orgClock snap)))
              (should clk)
              (should (eq (alist-get 'running clk) t))
              (should (equal (alist-get 'task clk) "Ship org-clock header"))
              (should (integerp (alist-get 'elapsedSeconds clk)))
              (should (integerp (alist-get 'capturedAtMs clk)))
              (should (equal (alist-get 'effort clk) "1:00")))
            (should-not (alist-get 'orgClock (emacs-android-widget-snapshot "clock-hidden" "dark")))
            (let ((emacs-android-widget-show-org-clock nil))
              (should-not (alist-get 'orgClock (emacs-android-widget-snapshot "clock-demo" "dark")))
              (should (alist-get 'orgClock (emacs-android-widget-snapshot "clock-forced" "dark"))))
            (let ((went-to-clock nil))
              (cl-letf (((symbol-function 'org-clock-goto)
                         (lambda (&optional _select) (setq went-to-clock t))))
                (let ((resp (emacs-android-widget--handle-tap
                             '((widget . "clock-demo") (action . "__org_clock_goto__")))))
                  (should went-to-clock)
                  (should (eq (alist-get 'openEmacs resp) t)))))
            (let* ((resp (emacs-android-widget--handle-tap
                          '((widget . "clock-demo") (action . "__org_clock_out__"))))
                   (snap (alist-get 'snapshot resp)))
              (should (eq (alist-get 'openEmacs resp) :json-false))
              (should-not (org-clocking-p))
              (should-not (alist-get 'orgClock snap)))
            (org-clock-in)
            (org-clock-out)
            (should-not (alist-get 'orgClock (emacs-android-widget-snapshot "clock-demo" "dark"))))
        (when (and (fboundp 'org-clocking-p) (ignore-errors (org-clocking-p)))
          (ignore-errors (org-clock-cancel)))))))

(ert-deftest eaw-test-org-clock-push-and-idle-reconcile ()
  (require 'org)
  (require 'org-clock)
  (eaw-test--with-clean-state
    (let ((emacs-android-widget-port 0)
          (emacs-android-widget-auto-refresh-hooks t)
          (emacs-android-widget-show-org-clock t)
          (rx "")
          (client nil))
      (unwind-protect
          (with-temp-buffer
            (org-mode)
            (insert "* TODO Read fiction\n")
            (goto-char (point-min))
            (emacs-android-widget-mode 1)
            (let ((port (process-contact emacs-android-widget--server :service)))
              (setq client
                    (make-network-process
                     :name "eaw-test-clock-events"
                     :host "127.0.0.1"
                     :service port
                     :family 'ipv4
                     :coding 'binary
                     :noquery t
                     :filter (lambda (_p chunk) (setq rx (concat rx chunk)))
                     :sentinel #'ignore))
              (process-send-string
               client
               (format "GET /events HTTP/1.1\r\nHost: 127.0.0.1:%d\r\n\r\n" port)))
            (let ((deadline (+ (float-time) 2.0)))
              (while (and (not (string-match-p "\"connected\"" rx))
                          (< (float-time) deadline))
                (accept-process-output nil 0.02)))
            (should (string-match-p "\"orgClock\":null" rx))

            (setq rx "")
            (org-clock-in)
            (let ((deadline (+ (float-time) 1.0)))
              (while (and (not (string-match-p "\"Read fiction\"" rx))
                          (< (float-time) deadline))
                (accept-process-output nil 0.02)))
            (should (string-match-p "\"event\":\"refresh\"" rx))
            (should (string-match-p "\"Read fiction\"" rx))

            (let ((emacs-android-widget--closing t))
              (should-not (alist-get 'orgClock (emacs-android-widget-snapshot (buffer-name) "dark"))))

            (setq rx "")
            (org-clock-out)
            (let ((deadline (+ (float-time) 1.0)))
              (while (and (not (string-match-p "\"orgClock\":null" rx))
                          (< (float-time) deadline))
                (accept-process-output nil 0.02)))
            (should (string-match-p "\"event\":\"refresh\"" rx))
            (should (string-match-p "\"orgClock\":null" rx))

            (org-clock-in)
            (accept-process-output nil 0.05)
            (setq rx "")
            (move-marker org-clock-marker nil)
            (setq org-clock-current-task nil)
            (emacs-android-widget--on-idle)
            (let ((deadline (+ (float-time) 1.0)))
              (while (and (not (string-match-p "\"orgClock\":null" rx))
                          (< (float-time) deadline))
                (accept-process-output nil 0.02)))
            (should (string-match-p "\"event\":\"refresh\"" rx))
            (should (string-match-p "\"orgClock\":null" rx))
            (should-not (string-match-p "\"widget\":\"default\"" rx)))
        (when (and client (process-live-p client))
          (delete-process client))
        (when (and (fboundp 'org-clocking-p) (ignore-errors (org-clocking-p)))
          (ignore-errors (org-clock-cancel)))))))

(ert-deftest eaw-test-org-links-render-description ()
  (require 'org)
  (eaw-test--with-clean-state
    (with-temp-buffer
      (insert "* Read [[agenda:pf][fiction]] and [[https://example.com]]\n")
      (org-mode)
      (goto-char (point-min))
      (let* ((snap (emacs-android-widget-snapshot (buffer-name) "dark"))
             (l1 (aref (alist-get 'lines snap) 0))
             (text (alist-get 'text l1))
             (spans (append (alist-get 'spans l1) nil))
             (span-at (lambda (idx)
                        (cl-find-if (lambda (sp)
                                      (and (<= (alist-get 'start sp) idx)
                                           (< idx (alist-get 'end sp))))
                                    spans))))
        (should (equal text "* Read fiction and https://example.com"))
        (let ((fic-sp (funcall span-at 7))
              (url-sp (funcall span-at 19)))
          (should (alist-get 'fg fic-sp))
          (should (eq (alist-get 'underline fic-sp) t))
          (should (alist-get 'fg url-sp))
          (should (eq (alist-get 'underline url-sp) t)))))
    (let* ((line (emacs-android-widget--serialize-line
                  "See [[agenda:pf][fiction]]!" 1 'exact nil nil "dark" t))
           (spans (append (alist-get 'spans line) nil)))
      (should (equal (alist-get 'text line) "See fiction!"))
      (should (= (length spans) 1))
      (should (= (alist-get 'start (car spans)) 4))
      (should (= (alist-get 'end (car spans)) 11))
      (should (alist-get 'fg (car spans)))
      (should (eq (alist-get 'underline (car spans)) t)))
    (let ((plain (emacs-android-widget--serialize-line
                  "x = [[a][b]]" 1 'exact nil nil "dark" nil)))
      (should (equal (alist-get 'text plain) "x = [[a][b]]")))))

(ert-deftest eaw-test-parse-query ()
  (should (equal (emacs-android-widget--parse-query "name=hello%20world&theme=dark")
                 '(("name" . "hello world") ("theme" . "dark"))))
  (should (equal (emacs-android-widget--parse-query "k=a=b=c")
                 '(("k" . "a=b=c"))))
  (should (null (emacs-android-widget--parse-query "")))
  (should (null (emacs-android-widget--parse-query nil))))

;;; Live Loopback HTTP Integration Tests

(ert-deftest eaw-test-http-server-endpoints ()
  (eaw-test--with-clean-state
    (let ((emacs-android-widget-port 0)
          (emacs-android-widget-token "secret123")
          (tap-count 0))
      (emacs-android-widget-define
       "demo?1"
       :generator (lambda () "alpha\nbeta")
       :title "Demo"
       :on-tap (lambda (line text)
                 (setq tap-count (1+ tap-count))
                 (should (= line 2))
                 (should (equal text "beta"))
                 '(:open-emacs nil)))
      (emacs-android-widget-mode 1)
      (should (process-live-p emacs-android-widget--server))
      (let ((port (process-contact emacs-android-widget--server :service)))
        ;; GET /health does not require auth.
        (let ((r (eaw-test--parse-http-response
                  (eaw-test--http-request
                   port "GET /health HTTP/1.1\r\nHost: 127.0.0.1\r\n\r\n"))))
          (should (string-prefix-p "HTTP/1.1 200 OK" (plist-get r :status)))
          (should (eq (alist-get 'ok (plist-get r :json)) t))
          (should (member "demo?1" (alist-get 'widgets (plist-get r :json)))))

        ;; GET /widget without token -> 401.
        (let ((r (eaw-test--parse-http-response
                  (eaw-test--http-request
                   port "GET /widget?name=demo?1 HTTP/1.1\r\nHost: 127.0.0.1\r\n\r\n"))))
          (should (string-prefix-p "HTTP/1.1 401 Unauthorized" (plist-get r :status))))

        ;; GET /widget with token and '?' inside query value -> 200.
        (let ((r (eaw-test--parse-http-response
                  (eaw-test--http-request
                   port
                   (concat "GET /widget?name=demo?1&theme=dark HTTP/1.1\r\n"
                           "Host: 127.0.0.1\r\n"
                           "Authorization: Bearer secret123\r\n\r\n")))))
          (should (string-prefix-p "HTTP/1.1 200 OK" (plist-get r :status)))
          (should (equal (alist-get 'title (plist-get r :json)) "Demo"))
          (should (= (length (alist-get 'lines (plist-get r :json))) 2)))

        ;; POST /tap valid JSON -> 200 and invokes handler.
        (let* ((body "{\"widget\":\"demo?1\",\"line\":2}")
               (req (format (concat "POST /tap HTTP/1.1\r\n"
                                    "Host: 127.0.0.1\r\n"
                                    "Authorization: Bearer secret123\r\n"
                                    "Content-Length: %d\r\n\r\n%s")
                            (string-bytes body) body))
               (r (eaw-test--parse-http-response
                   (eaw-test--http-request port req))))
          (should (string-prefix-p "HTTP/1.1 200 OK" (plist-get r :status)))
          (should (= tap-count 1))
          (should (eq (alist-get 'openEmacs (plist-get r :json)) :json-false)))

        ;; POST /tap invalid JSON -> 400 Bad Request.
        (let* ((body "{bad json")
               (req (format (concat "POST /tap HTTP/1.1\r\n"
                                    "Host: 127.0.0.1\r\n"
                                    "Authorization: Bearer secret123\r\n"
                                    "Content-Length: %d\r\n\r\n%s")
                            (string-bytes body) body))
               (r (eaw-test--parse-http-response
                   (eaw-test--http-request port req))))
          (should (string-prefix-p "HTTP/1.1 400 Bad Request" (plist-get r :status))))

        ;; Unknown path -> 404.
        (let ((r (eaw-test--parse-http-response
                  (eaw-test--http-request
                   port
                   (concat "GET /nope HTTP/1.1\r\n"
                           "Host: 127.0.0.1\r\n"
                           "Authorization: Bearer secret123\r\n\r\n")))))
          (should (string-prefix-p "HTTP/1.1 404 Not Found" (plist-get r :status))))

        ;; Malformed request line -> 400.
        (let ((r (eaw-test--parse-http-response
                  (eaw-test--http-request port "GARBAGE\r\n\r\n"))))
          (should (string-prefix-p "HTTP/1.1 400 Bad Request" (plist-get r :status))))

        ;; Oversized payload (> 131072 bytes) -> 413 and does NOT run tap handler.
        (let* ((big (make-string 132000 ?x))
               (body (format "{\"widget\":\"demo?1\",\"line\":2,\"pad\":\"%s\"}" big))
               (req (format (concat "POST /tap HTTP/1.1\r\n"
                                    "Host: 127.0.0.1\r\n"
                                    "Authorization: Bearer secret123\r\n"
                                    "Content-Length: %d\r\n\r\n%s")
                            (string-bytes body) body))
               (r (eaw-test--parse-http-response
                   (eaw-test--http-request port req))))
          (should (string-prefix-p "HTTP/1.1 413 Payload Too Large" (plist-get r :status)))
          (should (= tap-count 1)))

        ;; GET /events receives connected + pushed refresh event.
        (let* ((received "")
               (ev-proc (make-network-process
                         :name "eaw-test-events"
                         :host "127.0.0.1"
                         :service port
                         :family 'ipv4
                         :coding 'binary
                         :noquery t
                         :filter (lambda (_p s) (setq received (concat received s)))
                         :sentinel #'ignore)))
          (unwind-protect
              (progn
                (process-send-string
                 ev-proc
                 (concat "GET /events HTTP/1.1\r\n"
                         "Host: 127.0.0.1\r\n"
                         "Authorization: Bearer secret123\r\n\r\n"))
                (let ((deadline (+ (float-time) 2.0)))
                  (while (and (not (string-match-p "\"connected\"" received))
                              (< (float-time) deadline))
                    (accept-process-output nil 0.02)))
                (should (string-match-p "\"connected\"" received))
                (emacs-android-widget-refresh "demo?1" t)
                (let ((deadline (+ (float-time) 2.0)))
                  (while (and (not (string-match-p "\"refresh\"" received))
                              (< (float-time) deadline))
                    (accept-process-output nil 0.02)))
                (should (string-match-p "\"event\":\"refresh\"" received))
                (should (string-match-p "\"widget\":\"demo\\?1\"" received)))
            (when (process-live-p ev-proc)
              (delete-process ev-proc)))))
      (emacs-android-widget-mode -1)
      (should (null emacs-android-widget--server))
      (should (null emacs-android-widget--event-clients))
      (should (null emacs-android-widget--idle-timer)))))

(provide 'emacs-android-widget-test)
;;; emacs-android-widget-test.el ends here
