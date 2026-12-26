;;; emacs-android-widget.el --- Mirror live Emacs buffers to an Android home-screen widget -*- lexical-binding: t; -*-

;; Copyright (C) 2026 David Johnston

;; Author: David Johnston <dvdjoh@gmail.com>
;; Maintainer: David Johnston <dvdjoh@gmail.com>
;; Version: 0.1.0
;; Package-Requires: ((emacs "29.1"))
;; Keywords: convenience, tools, comm
;; URL: https://github.com/nuts4nuts4nuts/.emacs.d
;; SPDX-License-Identifier: GPL-3.0-or-later

;; This file is not part of GNU Emacs.

;; This program is free software: you can redistribute it and/or modify
;; it under the terms of the GNU General Public License as published by
;; the Free Software Foundation, either version 3 of the License, or
;; (at your option) any later version.

;; This program is distributed in the hope that it will be useful,
;; but WITHOUT ANY WARRANTY; without even the implied warranty of
;; MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE.  See the
;; GNU General Public License for more details.

;; You should have received a copy of the GNU General Public License
;; along with this program.  If not, see <https://www.gnu.org/licenses/>.

;;; Commentary:

;; Serve live Emacs buffer snapshots (with text faces, line numbers,
;; scroll synchronization, push refreshes, and tap actions) over
;; loopback HTTP for the Emacs Buffer Widget Android companion app.
;;
;; Quick start:
;;
;;   (require 'emacs-android-widget)
;;   (emacs-android-widget-mode 1)
;;
;; Out of the box, configuring a widget with name "default" mirrors
;; your current Emacs buffer, and any existing buffer name (e.g.,
;; "*Org Agenda*", "inbox.org") can be mirrored directly.  For richer
;; widgets with custom generators, header buttons, and tap handlers,
;; use `emacs-android-widget-define'.

;;; Code:

(require 'cl-lib)
(require 'json)
(require 'subr-x)
(require 'url-util)

(defvar org-clock-heading)
(defvar org-clock-current-task)
(defvar org-clock-start-time)
(defvar org-clock-total-time)
(defvar org-clock-effort)
(defvar org-clock-task-overrun)
(declare-function org-clocking-p "org-clock" ())
(declare-function org-clock-get-clock-string "org-clock" ())
(declare-function org-clock-goto "org-clock" (&optional select))
(declare-function org-clock-out "org-clock" (&optional switch-to-state fail-quietly at-time))

(defgroup emacs-android-widget nil
  "Mirror live Emacs buffers to an Android home-screen widget."
  :group 'convenience
  :prefix "emacs-android-widget-")

(defcustom emacs-android-widget-host "127.0.0.1"
  "Bind host for the loopback HTTP server."
  :type 'string
  :group 'emacs-android-widget)

(defcustom emacs-android-widget-port 18765
  "TCP port for the loopback HTTP server."
  :type 'integer
  :group 'emacs-android-widget)

(defcustom emacs-android-widget-token nil
  "Optional bearer token required on widget requests.
When non-nil and non-empty, requests to `/events', `/widget', and
`/tap' must include an `Authorization: Bearer <token>' header."
  :type '(choice (const :tag "Disabled (loopback only)" nil)
                 (string :tag "Bearer token"))
  :group 'emacs-android-widget)

(defcustom emacs-android-widget-max-lines 5000
  "Default maximum number of buffer lines sent to a widget.
Set to nil for no limit."
  :type '(choice (integer :tag "Max lines")
                 (const :tag "Unlimited" nil))
  :group 'emacs-android-widget)

(defcustom emacs-android-widget-max-line-length 400
  "Maximum number of characters per line sent to a widget."
  :type 'integer
  :group 'emacs-android-widget)

(defcustom emacs-android-widget-page-up-lines 30
  "Number of lines to step upward when tapping the widget's up button."
  :type 'integer
  :group 'emacs-android-widget)

(defcustom emacs-android-widget-context-lines-above 10
  "Default number of lines to include above Emacs's `window-start'.
Applies when `:sync-position' is non-nil.  Set to 0 to start at the exact
`window-start' line.  Individual widgets can override this with
`:context-lines-above' in `emacs-android-widget-define'."
  :type 'integer
  :group 'emacs-android-widget)

(defcustom emacs-android-widget-allow-any-buffer t
  "When non-nil, unregistered widget names mirror a buffer of the same name."
  :type 'boolean
  :group 'emacs-android-widget)

(defcustom emacs-android-widget-default-monospace t
  "Default monospace setting for mirrored buffers."
  :type 'boolean
  :group 'emacs-android-widget)

(defcustom emacs-android-widget-default-font-size 14.5
  "Default font size in Android sp for mirrored buffers."
  :type 'number
  :group 'emacs-android-widget)

(defcustom emacs-android-widget-font-lock-max-lines 500
  "Maximum number of lines from the snapshot start to eagerly font-lock.
Ensures off-screen and background buffers (such as Org files opened in the
background) have syntax faces before serialization.  Set to 0 or nil to
disable eager fontification."
  :type '(choice (integer :tag "Max lines to fontify")
                 (const :tag "Disabled" nil))
  :group 'emacs-android-widget)

(defcustom emacs-android-widget-default-preserve-colors 'auto
  "Default color preservation policy for buffer faces.
- `auto': preserve exact Emacs foreground and background colors when Emacs's
  frame background polarity matches the Android widget theme (`light' or
  `dark'), and adapt colors (preserving hue with readable contrast) when
  they differ.
- t: always send exact Emacs face foreground and background colors.
- nil: never send face colors (always use Material You colors, keeping
  bold, italic, underline, and strikethrough)."
  :type '(choice (const :tag "Auto (exact when matching, adapted otherwise)" auto)
                 (const :tag "Always preserve exact Emacs face colors" t)
                 (const :tag "Use Material You colors only" nil))
  :group 'emacs-android-widget)

(defcustom emacs-android-widget-face-fallbacks
  '((org-todo                 . ("#C62828" . "#FF7B72"))
    (org-done                 . ("#2E7D32" . "#7EE787"))
    (org-headline-done        . ("#7A6F6F" . "#9E9595"))
    (org-level-1              . ("#1565C0" . "#79C0FF"))
    (org-level-2              . ("#6A1B9A" . "#D2A8FF"))
    (org-level-3              . ("#00695C" . "#56D4C2"))
    (org-level-4              . ("#AD5A00" . "#FFA657"))
    (org-level-5              . ("#283593" . "#9FA8DA"))
    (org-level-6              . ("#0277BD" . "#64B5F6"))
    (org-level-7              . ("#558B2F" . "#AED581"))
    (org-level-8              . ("#8E24AA" . "#CE93D8"))
    (org-tag                  . ("#6D4C9E" . "#B8A1F5"))
    (org-priority             . ("#B45309" . "#F2CC60"))
    (org-date                 . ("#006B76" . "#76E3EA"))
    (org-special-keyword      . ("#5E35B1" . "#C4A7FF"))
    (org-scheduled            . ("#2E7D32" . "#7EE787"))
    (org-scheduled-today      . ("#1B5E20" . "#8CE99A"))
    (org-scheduled-previously . ("#C62828" . "#FF8A80"))
    (org-upcoming-deadline    . ("#C62828" . "#FF8A80"))
    (org-warning              . ("#C62828" . "#FF7B72"))
    (org-checkbox             . ("#00695C" . "#56D4C2"))
    (org-link                 . ("#1565C0" . "#79C0FF"))
    (org-code                 . ("#4E5D6C" . "#A5B4C6"))
    (org-verbatim             . ("#4E5D6C" . "#A5B4C6"))
    (org-drawer               . ("#5C6BC0" . "#9FA8DA"))
    (org-meta-line            . ("#616773" . "#9AA1B2"))
    (org-block                . ("#4E5D6C" . "#A5B4C6"))
    (org-hide                 . ("#C5C9D6" . "#424754"))
    (font-lock-keyword-face       . ("#7B1FA2" . "#D2A8FF"))
    (font-lock-function-name-face . ("#1565C0" . "#79C0FF"))
    (font-lock-string-face        . ("#2E7D32" . "#A5D6FF"))
    (font-lock-comment-face       . ("#616773" . "#8B949E"))
    (font-lock-type-face          . ("#00695C" . "#FFA657"))
    (font-lock-constant-face      . ("#AD5A00" . "#79C0FF"))
    (font-lock-variable-name-face . ("#8D4E00" . "#FFA657"))
    (font-lock-builtin-face       . ("#5E35B1" . "#D2A8FF"))
    (font-lock-warning-face       . ("#C62828" . "#FF7B72")))
  "Fallback `(LIGHT-HEX . DARK-HEX)' foreground colors for faces.
Used only when a face itself has an `unspecified' foreground (for example,
`org-tag' and `org-checkbox' in default Emacs, or Org/font-lock faces in a
minimal or headless frame).  Explicit foreground colors from your Emacs
theme always take precedence."
  :type '(alist :key-type symbol
                :value-type (cons (string :tag "Light theme hex")
                                  (string :tag "Dark theme hex")))
  :group 'emacs-android-widget)

(defcustom emacs-android-widget-broadcast-program nil
  "Program used to notify Android to refresh widgets.
When nil, automatically tries `termux-am' on Android."
  :type '(choice (const :tag "Auto-detect" nil)
                 (string :tag "Executable path"))
  :group 'emacs-android-widget)

(defcustom emacs-android-widget-android-package "com.emacsandroidwidget"
  "Android package ID of the companion widget app."
  :type 'string
  :group 'emacs-android-widget)

(defcustom emacs-android-widget-broadcast-action
  "com.emacsandroidwidget.ACTION_REFRESH"
  "Broadcast action sent to trigger an immediate widget refresh on Android."
  :type 'string
  :group 'emacs-android-widget)

(defcustom emacs-android-widget-refresh-debounce 0.6
  "Debounce interval in seconds for automatic push refreshes."
  :type 'number
  :group 'emacs-android-widget)

(defcustom emacs-android-widget-auto-refresh-hooks t
  "When non-nil, push widget refreshes on save and when Emacs loses focus."
  :type 'boolean
  :group 'emacs-android-widget)

(defcustom emacs-android-widget-show-org-clock t
  "When non-nil, include active `org-clock' info in widget snapshots.
When an Org clock is running, the Android widget renders the clocked task
and live elapsed timer in its header.  Individual widgets can override this
with `:show-clock' in `emacs-android-widget-define'."
  :type 'boolean
  :group 'emacs-android-widget)

(defvar emacs-android-widget-mode)

(defvar emacs-android-widget--registry (make-hash-table :test #'equal)
  "Hash table mapping widget name strings to plists.")

(defvar emacs-android-widget--server nil
  "Listening network process for the widget HTTP server.")

(defvar emacs-android-widget--refresh-timer nil
  "Debounce timer for pending Android refresh broadcasts.")

(defvar emacs-android-widget--pending-refresh-names nil
  "List of widget names awaiting a debounced refresh, or `all'.")

(defvar emacs-android-widget--served-counter 0
  "Monotonic counter incremented each time a `/widget' request is served.")

(defvar emacs-android-widget--event-clients nil
  "List of live client processes subscribed to `GET /events'.")

(defvar emacs-android-widget--idle-timer nil
  "Idle timer checking whether the active buffer changed since last push.")

(defvar emacs-android-widget--last-buffer-state nil
  "List of (BUFFER MODIFIED-TICK WINDOW-START) recorded at last auto-push.")

(defvar emacs-android-widget--last-clock-state nil
  "Last observed `org-clock' state recorded at last auto-push.")

(defvar emacs-android-widget--closing nil
  "Non-nil while Emacs is exiting in `emacs-android-widget--on-kill-emacs'.")

(defvar emacs-android-widget--up-offsets (make-hash-table :test #'equal)
  "Hash table mapping widget names to manual upward line offsets.")

(defvar emacs-android-widget--color-adapt-cache (make-hash-table :test #'equal)
  "Memoization cache mapping (HEX THEME IS-BG) to adapted `#RRGGBB' hex.")

;;; Registry & Token Helpers

;;;###autoload
(cl-defun emacs-android-widget-define
    (name &key
          buffer
          generator
          title
          subtitle
          (monospace emacs-android-widget-default-monospace)
          (font-size emacs-android-widget-default-font-size)
          (line-numbers nil)
          (max-lines emacs-android-widget-max-lines)
          (preserve-colors emacs-android-widget-default-preserve-colors)
          (sync-position t)
          (context-lines-above 'inherit)
          (show-clock 'inherit)
          (tap-mode 'open)
          on-tap
          on-open
          actions)
  "Register a named Android home-screen widget.

NAME is a string or symbol identifying the widget (configured in the
Android companion app).

Content source (at least one of BUFFER or GENERATOR should be provided):
- BUFFER: a buffer object, buffer name string, or 0-arg function returning
  a buffer.
- GENERATOR: a 0-arg function returning either a buffer or a (possibly
  propertized) string.  When both BUFFER and GENERATOR are supplied,
  GENERATOR is called first and then BUFFER is mirrored.

Display options:
- TITLE: string or 0-arg function (defaults to the mirrored buffer name).
- SUBTITLE: string or 0-arg function (defaults to current HH:MM time).
- MONOSPACE: non-nil to render in monospace font.
- FONT-SIZE: font size in Android sp.
- LINE-NUMBERS: non-nil to show line numbers.
- MAX-LINES: maximum lines included in the snapshot.
- PRESERVE-COLORS: `auto', t, or nil (see
  `emacs-android-widget-default-preserve-colors').
- SYNC-POSITION: non-nil (default) to start the snapshot at Emacs's
  visible `window-start'.
- CONTEXT-LINES-ABOVE: non-negative integer of lines to show above Emacs's
  `window-start' when SYNC-POSITION is non-nil, or `inherit' (default) to
  follow `emacs-android-widget-context-lines-above'.
- SHOW-CLOCK: t, nil, or `inherit' (default) to follow
  `emacs-android-widget-show-org-clock'.

Interaction options:
- TAP-MODE: `open' (default, taps may launch Emacs via trampoline activity)
  or `inline' (taps stay in background via broadcast with zero activity flash).
- ON-TAP: function `(lambda (line text) ...)' invoked when a buffer line is
  tapped.  May return a plist `(:open-emacs t|nil)' or a boolean (non-nil
  opens Emacs).  Defaults to jumping to LINE in the mirrored buffer and
  opening Emacs.
- ON-OPEN: 0-arg function invoked when the header title is tapped.
- ACTIONS: list of header button specs, each a plist:
  `(:id \"id\" :label \"+\" :handler fn :open-emacs t|nil)'."
  (let ((key (if (symbolp name) (symbol-name name) name)))
    (puthash key
             (list :name key
                   :buffer buffer
                   :generator generator
                   :title title
                   :subtitle subtitle
                   :monospace monospace
                   :font-size font-size
                   :line-numbers line-numbers
                   :max-lines max-lines
                   :preserve-colors preserve-colors
                   :sync-position sync-position
                   :context-lines-above context-lines-above
                   :show-clock show-clock
                   :tap-mode tap-mode
                   :on-tap on-tap
                   :on-open on-open
                   :actions actions)
             emacs-android-widget--registry)
    key))

;;;###autoload
(defun emacs-android-widget-undefine (name)
  "Remove registered widget NAME."
  (let ((key (if (symbolp name) (symbol-name name) name)))
    (remhash key emacs-android-widget--registry)))

(defun emacs-android-widget-list-names ()
  "Return a sorted list of registered widget names."
  (let (names)
    (maphash (lambda (k _v) (push k names)) emacs-android-widget--registry)
    (sort names #'string<)))

;;;###autoload
(defun emacs-android-widget-generate-token ()
  "Generate a random 32-character hexadecimal bearer token and return it.
When called interactively, also copy the token to the kill ring and
display it in the echo area."
  (interactive)
  (let* ((entropy (format "%S:%S:%S:%S:%S"
                          (current-time) (emacs-pid)
                          (random) (random) (random)))
         (token (substring (secure-hash 'sha256 entropy) 0 32)))
    (when (called-interactively-p 'any)
      (kill-new token)
      (message "Generated widget token (copied to kill ring): %s" token))
    token))

;;; Face & Buffer Serialization

(defun emacs-android-widget--hex-to-rgb (hex)
  "Convert `#RRGGBB' HEX string to list of floats `(R G B)' in [0.0, 1.0]."
  (when (and (stringp hex) (string-match-p "\\`#[0-9a-fA-F]\\{6\\}\\'" hex))
    (list (/ (string-to-number (substring hex 1 3) 16) 255.0)
          (/ (string-to-number (substring hex 3 5) 16) 255.0)
          (/ (string-to-number (substring hex 5 7) 16) 255.0))))

(defun emacs-android-widget--rgb-to-hex (r g b)
  "Convert floats R, G, B in [0.0, 1.0] to uppercase `#RRGGBB'."
  (format "#%02X%02X%02X"
          (max 0 (min 255 (round (* r 255.0))))
          (max 0 (min 255 (round (* g 255.0))))
          (max 0 (min 255 (round (* b 255.0))))))

(defun emacs-android-widget--srgb-linear (c)
  "Linearize sRGB component C in [0.0, 1.0]."
  (if (<= c 0.03928)
      (/ c 12.92)
    (expt (/ (+ c 0.055) 1.055) 2.4)))

(defun emacs-android-widget--relative-luminance (r g b)
  "Return WCAG 2.1 relative luminance for sRGB floats R, G, B."
  (+ (* 0.2126 (emacs-android-widget--srgb-linear r))
     (* 0.7152 (emacs-android-widget--srgb-linear g))
     (* 0.0722 (emacs-android-widget--srgb-linear b))))

(defun emacs-android-widget--contrast-ratio (l1 l2)
  "Return WCAG contrast ratio between relative luminances L1 and L2."
  (/ (+ (max l1 l2) 0.05)
     (+ (min l1 l2) 0.05)))

(defun emacs-android-widget--rgb-to-hsl (r g b)
  "Convert sRGB floats R, G, B to `(H S L)' in [0.0, 1.0]."
  (let* ((mx (max r g b))
         (mn (min r g b))
         (l (/ (+ mx mn) 2.0))
         (d (- mx mn)))
    (if (< d 1e-6)
        (list 0.0 0.0 l)
      (let* ((s (if (> l 0.5)
                    (/ d (- 2.0 mx mn))
                  (/ d (+ mx mn))))
             (h (cond
                 ((= mx r) (+ (/ (- g b) d) (if (< g b) 6.0 0.0)))
                 ((= mx g) (+ (/ (- b r) d) 2.0))
                 (t (+ (/ (- r g) d) 4.0)))))
        (list (/ h 6.0) s l)))))

(defun emacs-android-widget--hue-to-rgb (p q tt)
  "Helper for HSL-to-RGB conversion using P, Q, and hue offset TT."
  (let ((x (cond ((< tt 0.0) (+ tt 1.0))
                 ((> tt 1.0) (- tt 1.0))
                 (t tt))))
    (cond
     ((< x (/ 1.0 6.0)) (+ p (* (- q p) 6.0 x)))
     ((< x 0.5) q)
     ((< x (/ 2.0 3.0)) (+ p (* (- q p) (- (/ 2.0 3.0) x) 6.0)))
     (t p))))

(defun emacs-android-widget--hsl-to-rgb (h s l)
  "Convert `(H S L)' in [0.0, 1.0] to `(R G B)' floats in [0.0, 1.0]."
  (if (< s 1e-6)
      (list l l l)
    (let* ((q (if (< l 0.5)
                  (* l (+ 1.0 s))
                (- (+ l s) (* l s))))
           (p (- (* 2.0 l) q)))
      (list (emacs-android-widget--hue-to-rgb p q (+ h (/ 1.0 3.0)))
            (emacs-android-widget--hue-to-rgb p q h)
            (emacs-android-widget--hue-to-rgb p q (- h (/ 1.0 3.0)))))))

(defun emacs-android-widget--adapt-color (hex android-theme &optional is-bg)
  "Adapt `#RRGGBB' HEX for readability on ANDROID-THEME.
ANDROID-THEME is `\"light\"' or `\"dark\"'.  Preserves hue and vibrancy while
ensuring strong WCAG contrast on the target Material You widget surface.
When IS-BG is non-nil, produces a subtle background tint for ANDROID-THEME."
  (let ((rgb (emacs-android-widget--hex-to-rgb hex)))
    (if (or (null rgb) (not (member android-theme '("light" "dark"))))
        hex
      (let* ((cache-key (list hex android-theme (and is-bg t)))
             (cached (gethash cache-key emacs-android-widget--color-adapt-cache)))
        (or cached
            (let* ((hsl (apply #'emacs-android-widget--rgb-to-hsl rgb))
                   (h (nth 0 hsl))
                   (s (nth 1 hsl))
                   (l (nth 2 hsl))
                   (dark-p (equal android-theme "dark"))
                   (out-rgb
                    (if is-bg
                        (let ((bg-l (if dark-p 0.22 0.88))
                              (bg-s (min s 0.45)))
                          (emacs-android-widget--hsl-to-rgb h bg-s bg-l))
                      ;; Target surface luminance (~#1E2028 dark, ~#EEF0F8 light)
                      (let* ((surf-lum (if dark-p 0.015 0.865))
                             (min-cr 5.0)
                             (adj-s (if (> s 0.05) (min s 0.90) s))
                             (init-l (if dark-p
                                         (max 0.64 (min 0.84 (max l (- 1.0 l))))
                                       (max 0.22 (min 0.44 (min l (- 1.0 l))))))
                             (cand (emacs-android-widget--hsl-to-rgb h adj-s init-l))
                             (cr (emacs-android-widget--contrast-ratio
                                  (apply #'emacs-android-widget--relative-luminance cand)
                                  surf-lum)))
                        (if (>= cr min-cr)
                            cand
                          ;; Binary-search lightness toward higher contrast while keeping hue
                          (let ((lo (if dark-p init-l 0.10))
                                (hi (if dark-p 0.95 init-l))
                                (best cand))
                            (dotimes (_ 8)
                              (let* ((mid (/ (+ lo hi) 2.0))
                                     (mid-rgb (emacs-android-widget--hsl-to-rgb h adj-s mid))
                                     (mid-cr (emacs-android-widget--contrast-ratio
                                              (apply #'emacs-android-widget--relative-luminance mid-rgb)
                                              surf-lum)))
                                (if (>= mid-cr min-cr)
                                    (progn
                                      (setq best mid-rgb)
                                      (if dark-p (setq hi mid) (setq lo mid)))
                                  (if dark-p (setq lo mid) (setq hi mid)))))
                            best)))))
                   (result (apply #'emacs-android-widget--rgb-to-hex out-rgb)))
              (when (> (hash-table-count emacs-android-widget--color-adapt-cache) 512)
                (clrhash emacs-android-widget--color-adapt-cache))
              (puthash cache-key result emacs-android-widget--color-adapt-cache)
              result))))))

(defun emacs-android-widget--emacs-theme-polarity ()
  "Return \"dark\" or \"light\" based on the current Emacs frame."
  (let* ((bg-hex (emacs-android-widget--color-to-hex
                  (face-attribute 'default :background nil t)))
         (rgb (and bg-hex (emacs-android-widget--hex-to-rgb bg-hex))))
    (if rgb
        (if (< (apply #'emacs-android-widget--relative-luminance rgb) 0.5)
            "dark"
          "light")
      (let ((mode (or (frame-parameter nil 'background-mode)
                      (and (boundp 'frame-background-mode) frame-background-mode)
                      'light)))
        (if (eq mode 'dark) "dark" "light")))))

(defun emacs-android-widget--color-to-hex (color)
  "Convert Emacs COLOR name or hex string to `#RRGGBB', or nil if unspecified."
  (when (and (stringp color)
             (not (string-empty-p color))
             (not (member color '("unspecified" "unspecified-fg"
                                  "unspecified-bg" "none"))))
    (cond
     ((string-match-p "\\`#[0-9a-fA-F]\\{6\\}\\'" color)
      (upcase color))
     ((string-match-p "\\`#[0-9a-fA-F]\\{3\\}\\'" color)
      (upcase (format "#%c%c%c%c%c%c"
                      (aref color 1) (aref color 1)
                      (aref color 2) (aref color 2)
                      (aref color 3) (aref color 3))))
     ((string-match-p "\\`#[0-9a-fA-F]\\{12\\}\\'" color)
      (upcase (format "#%s%s%s"
                      (substring color 1 3)
                      (substring color 5 7)
                      (substring color 9 11))))
     (t
      (when-let* ((rgb (color-values color)))
        (upcase (format "#%02X%02X%02X"
                        (ash (nth 0 rgb) -8)
                        (ash (nth 1 rgb) -8)
                        (ash (nth 2 rgb) -8))))))))

(defun emacs-android-widget--fallback-color (face target-theme)
  "Return fallback `#RRGGBB' for FACE on TARGET-THEME, or nil if none."
  (when-let* ((pair (cdr (assq face emacs-android-widget-face-fallbacks))))
    (if (equal target-theme "dark") (cdr pair) (car pair))))

(defun emacs-android-widget--merge-face-spec (spec acc &optional target-theme seen)
  "Resolve face SPEC into plist ACC (:fg :bg :bold :italic :underline :strike).
TARGET-THEME is `\"light\"' or `\"dark\"' for fallback lookup; SEEN guards
against recursive entries in `face-remapping-alist'."
  (cond
   ((null spec) acc)
   ((symbolp spec)
    (if (memq spec seen)
        acc
      (let ((seen (cons spec seen)))
        ;; Honor buffer-local `face-remapping-alist' first when present.
        (when-let* ((remap (and (boundp 'face-remapping-alist)
                                (cdr (assq spec face-remapping-alist)))))
          (setq acc (emacs-android-widget--merge-face-spec
                     remap acc target-theme seen)))
        (cond
         ;; `org-hide' intentionally matches Emacs's bg to hide leading stars;
         ;; use a subtle muted color tuned for the Android widget surface.
         ((eq spec 'org-hide)
          (when (not (plist-get acc :fg))
            (when-let* ((muted (emacs-android-widget--fallback-color 'org-hide target-theme)))
              (setq acc (plist-put acc :fg muted))
              (setq acc (plist-put acc :fg-fixed t))))
          acc)
         ((facep spec)
          (let ((fg (face-attribute spec :foreground nil t))
                (bg (face-attribute spec :background nil t))
                (wt (face-attribute spec :weight nil t))
                (sl (face-attribute spec :slant nil t))
                (ul (face-attribute spec :underline nil t))
                (st (face-attribute spec :strike-through nil t)))
            (if (and (not (plist-get acc :fg)) (stringp fg)
                     (not (member fg '("unspecified" "unspecified-fg" "none"))))
                (setq acc (plist-put acc :fg fg))
              (when (not (plist-get acc :fg))
                (when-let* ((fb (emacs-android-widget--fallback-color spec target-theme)))
                  (setq acc (plist-put acc :fg fb))
                  (setq acc (plist-put acc :fg-fixed t)))))
            (when (and (not (plist-get acc :bg)) (stringp bg)
                       (not (member bg '("unspecified" "unspecified-bg" "none"))))
              (setq acc (plist-put acc :bg bg)))
            (when (and (not (plist-get acc :bold))
                       (memq wt '(bold extra-bold ultra-bold semi-bold)))
              (setq acc (plist-put acc :bold t)))
            (when (and (not (plist-get acc :italic))
                       (memq sl '(italic oblique)))
              (setq acc (plist-put acc :italic t)))
            (when (and (not (plist-get acc :underline))
                       ul (not (eq ul 'unspecified)))
              (setq acc (plist-put acc :underline t)))
            (when (and (not (plist-get acc :strike))
                       st (not (eq st 'unspecified)))
              (setq acc (plist-put acc :strike t)))
            acc))
         (t
          (when (not (plist-get acc :fg))
            (when-let* ((fb (emacs-android-widget--fallback-color spec target-theme)))
              (setq acc (plist-put acc :fg fb))
              (setq acc (plist-put acc :fg-fixed t))))
          acc)))))
   ((and (consp spec) (keywordp (car spec)))
    ;; Inline attribute plist, e.g. (:foreground "red" :weight bold)
    (let ((fg (plist-get spec :foreground))
          (bg (plist-get spec :background))
          (wt (plist-get spec :weight))
          (sl (plist-get spec :slant))
          (ul (plist-get spec :underline))
          (st (plist-get spec :strike-through))
          (inh (plist-get spec :inherit)))
      (when (and (not (plist-get acc :fg)) (stringp fg))
        (setq acc (plist-put acc :fg fg)))
      (when (and (not (plist-get acc :bg)) (stringp bg))
        (setq acc (plist-put acc :bg bg)))
      (when (and (not (plist-get acc :bold))
                 (memq wt '(bold extra-bold ultra-bold semi-bold)))
        (setq acc (plist-put acc :bold t)))
      (when (and (not (plist-get acc :italic))
                 (memq sl '(italic oblique)))
        (setq acc (plist-put acc :italic t)))
      (when (and (not (plist-get acc :underline))
                 ul (not (eq ul 'unspecified)))
        (setq acc (plist-put acc :underline t)))
      (when (and (not (plist-get acc :strike))
                 st (not (eq st 'unspecified)))
        (setq acc (plist-put acc :strike t)))
      (when inh
        (setq acc (emacs-android-widget--merge-face-spec inh acc target-theme seen)))
      acc))
   ((and (consp spec) (eq (car spec) 'foreground-color) (stringp (cdr spec)))
    (if (plist-get acc :fg) acc (plist-put acc :fg (cdr spec))))
   ((and (consp spec) (eq (car spec) 'background-color) (stringp (cdr spec)))
    (if (plist-get acc :bg) acc (plist-put acc :bg (cdr spec))))
   ((stringp spec)
    (if (plist-get acc :fg) acc (plist-put acc :fg spec)))
   ((listp spec)
    (dolist (item spec)
      (setq acc (emacs-android-widget--merge-face-spec item acc target-theme seen)))
    acc)
   (t acc)))

(defun emacs-android-widget--utf16-len (str)
  "Return the number of UTF-16 code units in STR."
  (let ((units 0)
        (len (length str))
        (i 0))
    (while (< i len)
      (let ((ch (aref str i)))
        (setq units (+ units (if (> ch #xFFFF) 2 1)))
        (setq i (1+ i))))
    units))

(defconst emacs-android-widget--org-link-bracket-re
  "\\[\\[\\(\\(?:[^][\\]\\|\\\\\\(?:\\\\\\\\\\)*[][]\\|\\\\+[^][]\\)+\\)]\\(?:\\[\\([^z-a]+?\\)]\\)?]"
  "Regexp matching Org bracket links `[[target]]' or `[[target][description]]'.")

(defun emacs-android-widget--invisible-org-link-p (inv)
  "Return non-nil if invisible property INV hides Org link syntax."
  (or (eq inv 'org-link)
      (and (listp inv) (memq 'org-link inv))))

(defun emacs-android-widget--render-org-links (str &optional fold-raw-links)
  "Collapse Org bracket links in STR to their visible descriptions.
Always strips characters marked with the `org-link' invisible property
\(preserving the description's faces, including `org-link').  When
FOLD-RAW-LINKS is non-nil, also collapses any remaining raw Org bracket
links `[[target][desc]]' or `[[target]]' and applies the `org-link' face."
  (let* ((len (length str))
         (pos 0)
         (parts nil)
         (stripped nil))
    (while (< pos len)
      (let ((next (or (next-single-property-change pos 'invisible str) len))
            (inv (get-text-property pos 'invisible str)))
        (if (emacs-android-widget--invisible-org-link-p inv)
            (setq stripped t)
          (push (substring str pos next) parts))
        (setq pos next)))
    (let ((out (if stripped
                   (apply #'concat (nreverse parts))
                 str)))
      (if (and fold-raw-links (string-search "[[" out))
          (let ((start 0)
                (chunks nil)
                (matched nil))
            (while (string-match emacs-android-widget--org-link-bracket-re out start)
              (setq matched t)
              (let* ((m-beg (match-beginning 0))
                     (m-end (match-end 0))
                     (desc-beg (match-beginning 2))
                     (desc-end (match-end 2))
                     (target-beg (match-beginning 1))
                     (target-end (match-end 1))
                     (vis (if desc-beg
                              (substring out desc-beg desc-end)
                            (substring out target-beg target-end)))
                     (existing-face (and (> (length vis) 0)
                                         (get-text-property 0 'face vis))))
                (when (> m-beg start)
                  (push (substring out start m-beg) chunks))
                (unless (or (eq existing-face 'org-link)
                            (and (listp existing-face) (memq 'org-link existing-face)))
                  (setq vis (copy-sequence vis))
                  (add-face-text-property 0 (length vis) 'org-link nil vis))
                (push vis chunks)
                (setq start m-end)))
            (if matched
                (progn
                  (when (< start (length out))
                    (push (substring out start) chunks))
                  (apply #'concat (nreverse chunks)))
              out))
        out))))

(defun emacs-android-widget--serialize-line
    (line-str line-num color-mode default-fg default-bg &optional target-theme fold-org-links)
  "Serialize LINE-STR at LINE-NUM into an alist suitable for JSON encoding.
COLOR-MODE may be `exact' (or t), `adapt', or nil.  When non-nil, include
resolved hex colors distinct from DEFAULT-FG and DEFAULT-BG; in `adapt' mode,
colors are contrast-adapted for TARGET-THEME (`\"light\"' or `\"dark\"').
When FOLD-ORG-LINKS is non-nil, unfontified Org bracket links are also
collapsed to their description with `org-link' highlighting."
  (let* ((rendered (emacs-android-widget--render-org-links line-str fold-org-links))
         (truncated (if (> (length rendered) emacs-android-widget-max-line-length)
                        (substring rendered 0 emacs-android-widget-max-line-length)
                      rendered))
         (len (length truncated))
         (pos 0)
         (utf16-pos 0)
         (theme (or target-theme "light"))
         (adapt-p (eq color-mode 'adapt))
         (spans nil))
    (while (< pos len)
      (let* ((next (or (next-single-property-change pos 'face truncated) len))
             (next-fl (or (next-single-property-change pos 'font-lock-face truncated) len))
             (end (min next next-fl))
             (seg (substring truncated pos end))
             (seg-u16 (emacs-android-widget--utf16-len seg))
             (f1 (get-text-property pos 'face truncated))
             (f2 (get-text-property pos 'font-lock-face truncated))
             (face-val (cond ((and f1 f2) (list f1 f2))
                             (f1 f1)
                             (t f2))))
        (when face-val
          (let* ((resolved (emacs-android-widget--merge-face-spec face-val nil theme))
                 (fg-fixed (plist-get resolved :fg-fixed))
                 (raw-fg (and color-mode
                              (emacs-android-widget--color-to-hex (plist-get resolved :fg))))
                 (raw-bg (and color-mode
                              (emacs-android-widget--color-to-hex (plist-get resolved :bg))))
                 (fg (and raw-fg (not (equal raw-fg default-fg))
                          (if (and adapt-p (not fg-fixed))
                              (emacs-android-widget--adapt-color raw-fg theme nil)
                            raw-fg)))
                 (bg (and raw-bg (not (equal raw-bg default-bg))
                          (if adapt-p
                              (emacs-android-widget--adapt-color raw-bg theme t)
                            raw-bg)))
                 (bold (and (plist-get resolved :bold) t))
                 (italic (and (plist-get resolved :italic) t))
                 (underline (and (plist-get resolved :underline) t))
                 (strike (and (plist-get resolved :strike) t)))
            (when (or fg bg bold italic underline strike)
              (let ((span `((start . ,utf16-pos)
                            (end . ,(+ utf16-pos seg-u16)))))
                (when fg (push `(fg . ,fg) span))
                (when bg (push `(bg . ,bg) span))
                (when bold (push `(bold . t) span))
                (when italic (push `(italic . t) span))
                (when underline (push `(underline . t) span))
                (when strike (push `(strike . t) span))
                (push (nreverse span) spans)))))
        (setq utf16-pos (+ utf16-pos seg-u16)
              pos end)))
    `((line . ,line-num)
      (text . ,(substring-no-properties truncated))
      (spans . ,(vconcat (nreverse spans))))))

(defun emacs-android-widget--color-mode (policy android-theme)
  "Return color mode (`exact', `adapt', or nil) for POLICY and ANDROID-THEME."
  (cond
   ((eq policy t) 'exact)
   ((null policy) nil)
   ((eq policy 'auto)
    (if (member android-theme '("light" "dark"))
        (if (equal android-theme (emacs-android-widget--emacs-theme-polarity))
            'exact
          'adapt)
      'exact))
   (t nil)))

(defun emacs-android-widget--should-preserve-colors (policy android-theme)
  "Return non-nil if face colors should be emitted for POLICY and ANDROID-THEME."
  (not (null (emacs-android-widget--color-mode policy android-theme))))

(defun emacs-android-widget--resolve-spec (name)
  "Return widget spec plist for NAME, or synthesize a fallback buffer spec."
  (or (gethash name emacs-android-widget--registry)
      (cond
       ((equal name "default")
        (list :name "default"
              :buffer (lambda () (window-buffer (selected-window)))
              :title "Emacs"
              :subtitle (lambda ()
                          (format "%s · %s"
                                  (buffer-name (window-buffer (selected-window)))
                                  (format-time-string "%H:%M")))
              :monospace emacs-android-widget-default-monospace
              :font-size emacs-android-widget-default-font-size
              :line-numbers nil
              :max-lines emacs-android-widget-max-lines
              :preserve-colors emacs-android-widget-default-preserve-colors
              :sync-position t
              :tap-mode 'open))
       ((and emacs-android-widget-allow-any-buffer
             (stringp name)
             (get-buffer name))
        (list :name name
              :buffer name
              :monospace emacs-android-widget-default-monospace
              :font-size emacs-android-widget-default-font-size
              :line-numbers nil
              :max-lines emacs-android-widget-max-lines
              :preserve-colors emacs-android-widget-default-preserve-colors
              :sync-position t
              :tap-mode 'open))
       (t nil))))

(defun emacs-android-widget--resolve-buffer (spec)
  "Return a buffer or string for widget SPEC."
  (let* ((gen (plist-get spec :generator))
         (buf-spec (plist-get spec :buffer))
         (gen-res (when (functionp gen) (funcall gen))))
    (cond
     (buf-spec
      (cond
       ((bufferp buf-spec) (and (buffer-live-p buf-spec) buf-spec))
       ((stringp buf-spec) (get-buffer buf-spec))
       ((functionp buf-spec)
        (let ((res (funcall buf-spec)))
          (cond ((bufferp res) (and (buffer-live-p res) res))
                ((stringp res) (get-buffer res))
                (t nil))))
       (t nil)))
     ((bufferp gen-res) (and (buffer-live-p gen-res) gen-res))
     ((stringp gen-res) gen-res)
     (t nil))))

(defun emacs-android-widget--eval-field (val default)
  "Evaluate VAL if it is a function, else return VAL or DEFAULT."
  (cond
   ((functionp val) (funcall val))
   (val val)
   (t default)))

(defun emacs-android-widget--buffer-top-pos (buf)
  "Return the top visible position for BUF (using `window-start' if shown)."
  (let ((win (or (and (eq (window-buffer (selected-window)) buf)
                      (selected-window))
                 (get-buffer-window buf t))))
    (with-current-buffer buf
      (let ((pos (if win (window-start win) (point))))
        (max (point-min) (min pos (point-max)))))))

(defun emacs-android-widget--ensure-font-lock (start-pos max-lines)
  "Eagerly fontify up to MAX-LINES from START-POS in the current buffer."
  (when (and (or (bound-and-true-p font-lock-mode)
                 (and (boundp 'font-lock-defaults) font-lock-defaults))
             (fboundp 'font-lock-ensure)
             emacs-android-widget-font-lock-max-lines
             (> emacs-android-widget-font-lock-max-lines 0))
    (save-excursion
      (goto-char start-pos)
      (let* ((limit-lines (if max-lines
                              (min max-lines emacs-android-widget-font-lock-max-lines)
                            emacs-android-widget-font-lock-max-lines))
             (fl-end (progn
                       (forward-line limit-lines)
                       (min (point) (+ start-pos 65536) (point-max)))))
        (when (> fl-end start-pos)
          (ignore-errors (font-lock-ensure start-pos fl-end)))))))

(defun emacs-android-widget--serialize-buffer-content
    (source max-lines color-mode &optional sync-position up-offset target-theme)
  "Extract up to MAX-LINES serialized lines from buffer or string SOURCE.
COLOR-MODE is `exact', `adapt', or nil; TARGET-THEME is `\"light\"' or
`\"dark\"'.  Return a plist `(:lines VEC :start-line N :has-above BOOL)'.
When SYNC-POSITION is non-nil and SOURCE is a buffer, start at Emacs's
visible `window-start' minus UP-OFFSET lines so the widget jumps there
instantly with zero scroll animation."
  (let ((default-fg (emacs-android-widget--color-to-hex
                     (face-attribute 'default :foreground nil t)))
        (default-bg (emacs-android-widget--color-to-hex
                     (face-attribute 'default :background nil t)))
        (theme (or target-theme (emacs-android-widget--emacs-theme-polarity)))
        (lines nil)
        (start-line 1)
        (has-above nil))
    (cond
     ((bufferp source)
      (let ((top-pos (if sync-position
                         (emacs-android-widget--buffer-top-pos source)
                       nil)))
        (with-current-buffer source
          (save-excursion
            (save-restriction
              ;; Respect narrowing so narrowed buffers mirror only the narrowed view.
              (let ((min-line (line-number-at-pos (point-min) t))
                    (start-pos (point-min)))
                (setq start-line min-line)
                (when top-pos
                  (goto-char top-pos)
                  (let* ((top-line (line-number-at-pos (point) t))
                         (offset (max 0 (or up-offset 0)))
                         (target-start-line (max min-line (- top-line offset))))
                    (setq start-line target-start-line
                          has-above (> target-start-line min-line))
                    (forward-line (- target-start-line top-line))
                    (setq start-pos (line-beginning-position))))
                (emacs-android-widget--ensure-font-lock start-pos max-lines)
                (goto-char start-pos)
                (let ((line-num (line-number-at-pos (point) t))
                      (org-buf-p (derived-mode-p 'org-mode 'org-agenda-mode))
                      (count 0)
                      (done nil))
                  (while (and (not done) (or (null max-lines) (< count max-lines)))
                    (let* ((bol (line-beginning-position))
                           (eol (line-end-position))
                           (raw (buffer-substring bol eol)))
                      (push (emacs-android-widget--serialize-line
                             raw line-num color-mode default-fg default-bg theme org-buf-p)
                            lines))
                    (setq count (1+ count)
                          line-num (1+ line-num))
                    (if (= (line-end-position) (point-max))
                        (setq done t)
                      (forward-line 1))))))))))
     ((stringp source)
      (let ((raw-lines (split-string source "\n"))
            (line-num 1))
        (while (and raw-lines (or (null max-lines) (<= line-num max-lines)))
          (push (emacs-android-widget--serialize-line
                 (car raw-lines) line-num color-mode default-fg default-bg theme)
                lines)
          (setq raw-lines (cdr raw-lines)
                line-num (1+ line-num))))))
    (list :lines (vconcat (nreverse lines))
          :start-line start-line
          :has-above has-above)))

(defun emacs-android-widget--org-clock-info ()
  "Return an alist describing the active `org-clock', or nil if not clocking."
  (when (and (not emacs-android-widget--closing)
             (fboundp 'org-clocking-p)
             (ignore-errors (org-clocking-p)))
    (let* ((raw-task (cond
                      ((and (boundp 'org-clock-heading)
                            (stringp org-clock-heading)
                            (not (string-empty-p (string-trim org-clock-heading))))
                       org-clock-heading)
                      ((and (boundp 'org-clock-current-task)
                            (stringp org-clock-current-task)
                            (not (string-empty-p (string-trim org-clock-current-task))))
                       org-clock-current-task)
                      (t "Clocked in")))
           (task (string-trim (substring-no-properties raw-task)))
           (total-mins (or (and (boundp 'org-clock-total-time)
                                (numberp org-clock-total-time)
                                org-clock-total-time)
                           0))
           (current-secs (if (and (boundp 'org-clock-start-time) org-clock-start-time)
                             (max 0 (floor (float-time (time-since org-clock-start-time))))
                           0))
           (elapsed-secs (+ (round (* total-mins 60)) current-secs))
           (effort (and (boundp 'org-clock-effort)
                        (stringp org-clock-effort)
                        (not (string-empty-p (string-trim org-clock-effort)))
                        (string-trim (substring-no-properties org-clock-effort))))
           (overrun (and (boundp 'org-clock-task-overrun)
                         org-clock-task-overrun
                         t))
           (clock-str (when (fboundp 'org-clock-get-clock-string)
                        (let ((s (ignore-errors (org-clock-get-clock-string))))
                          (when (stringp s)
                            (string-trim (substring-no-properties s))))))
           (captured-at-ms (floor (* (float-time) 1000.0))))
      `((running . t)
        (task . ,task)
        (elapsedSeconds . ,elapsed-secs)
        (capturedAtMs . ,captured-at-ms)
        ,@(when effort `((effort . ,effort)))
        ,@(when overrun `((overrun . t)))
        ,@(when clock-str `((text . ,clock-str)))))))

(defun emacs-android-widget-snapshot (name &optional android-theme)
  "Build the snapshot alist for widget NAME and optional ANDROID-THEME."
  (let ((spec (emacs-android-widget--resolve-spec name)))
    (if (null spec)
        `((version . 1)
          (name . ,name)
          (title . ,name)
          (subtitle . "Not found")
          (monospace . t)
          (fontSize . ,emacs-android-widget-default-font-size)
          (lineNumbers . :json-false)
          (tapMode . "open")
          (actions . [])
          (lines . [((line . 1)
                     (text . ,(format "No widget or buffer named \"%s\"." name))
                     (spans . []))]))
      (let* ((source (emacs-android-widget--resolve-buffer spec))
             (buf-name (if (bufferp source) (buffer-name source) name))
             (title (emacs-android-widget--eval-field (plist-get spec :title) buf-name))
             (subtitle (emacs-android-widget--eval-field
                        (plist-get spec :subtitle)
                        (format-time-string "%H:%M")))
             (monospace (if (plist-get spec :monospace) t :json-false))
             (font-size (or (plist-get spec :font-size)
                            emacs-android-widget-default-font-size))
             (line-numbers (if (plist-get spec :line-numbers) t :json-false))
             (max-lines (or (plist-get spec :max-lines)
                            emacs-android-widget-max-lines))
             (color-mode (emacs-android-widget--color-mode
                          (plist-get spec :preserve-colors)
                          android-theme))
             (target-theme (if (member android-theme '("light" "dark"))
                               android-theme
                             (emacs-android-widget--emacs-theme-polarity)))
             (tap-mode (if (eq (plist-get spec :tap-mode) 'inline) "inline" "open"))
             (sync-pos (if (plist-member spec :sync-position)
                           (plist-get spec :sync-position)
                         t))
             (show-clock-opt (if (plist-member spec :show-clock)
                                 (let ((v (plist-get spec :show-clock)))
                                   (if (eq v 'inherit)
                                       emacs-android-widget-show-org-clock
                                     v))
                               emacs-android-widget-show-org-clock))
             (org-clock (when show-clock-opt
                          (emacs-android-widget--org-clock-info)))
             (base-context-above
              (max 0 (or (if (plist-member spec :context-lines-above)
                             (let ((v (plist-get spec :context-lines-above)))
                               (if (eq v 'inherit)
                                   emacs-android-widget-context-lines-above
                                 v))
                           emacs-android-widget-context-lines-above)
                         0)))
             (up-offset (+ base-context-above
                           (or (gethash name emacs-android-widget--up-offsets) 0)))
             (serialized
              (if source
                  (emacs-android-widget--serialize-buffer-content
                   source max-lines color-mode sync-pos up-offset target-theme)
                (list :lines (vector `((line . 1)
                                       (text . ,(format "Buffer \"%s\" is not open." name))
                                       (spans . [])))
                      :start-line 1
                      :has-above nil)))
             (lines (plist-get serialized :lines))
             (start-line (plist-get serialized :start-line))
             (has-above (plist-get serialized :has-above))
             (raw-actions (plist-get spec :actions))
             (all-actions
              (append
               (when (and has-above (< (length raw-actions) 3))
                 (list '(:id "__scroll_up__" :label "↑" :open-emacs nil)))
               raw-actions))
             (actions-vec
              (vconcat
               (mapcar (lambda (a)
                         `((id . ,(plist-get a :id))
                           (label . ,(plist-get a :label))
                           (openEmacs . ,(if (plist-get a :open-emacs) t :json-false))))
                       all-actions))))
        `((version . 1)
          (name . ,name)
          (buffer . ,buf-name)
          (title . ,title)
          (subtitle . ,subtitle)
          (monospace . ,monospace)
          (fontSize . ,font-size)
          (lineNumbers . ,line-numbers)
          (startLine . ,start-line)
          (tapMode . ,tap-mode)
          ,@(when org-clock `((orgClock . ,org-clock)))
          (actions . ,actions-vec)
          (lines . ,lines))))))

;;; Tap Dispatch

(defun emacs-android-widget--default-open-buffer (spec &optional line)
  "Switch Emacs to SPEC's buffer and optionally jump to LINE."
  (let ((source (emacs-android-widget--resolve-buffer spec)))
    (when (bufferp source)
      (pop-to-buffer-same-window source)
      (when (and (integerp line) (> line 0))
        (let ((min-line (line-number-at-pos (point-min) t)))
          (goto-char (point-min))
          (forward-line (max 0 (- line min-line)))
          (recenter)))))
  t)

(defun emacs-android-widget--handle-tap (payload)
  "Execute tap PAYLOAD alist and return a response alist."
  (let* ((name (or (alist-get 'widget payload) "default"))
         (action (alist-get 'action payload))
         (line (alist-get 'line payload))
         (theme (alist-get 'theme payload))
         (spec (emacs-android-widget--resolve-spec name))
         (open-emacs nil))
    (cond
     ((equal action "__org_clock_goto__")
      (when (and (fboundp 'org-clocking-p)
                 (ignore-errors (org-clocking-p))
                 (fboundp 'org-clock-goto))
        (ignore-errors (org-clock-goto)))
      (setq open-emacs t))
     ((equal action "__org_clock_out__")
      (when (and (fboundp 'org-clocking-p)
                 (ignore-errors (org-clocking-p))
                 (fboundp 'org-clock-out))
        (ignore-errors (org-clock-out)))
      (setq open-emacs nil))
     (spec
      (cond
       ((equal action "__scroll_up__")
        (let ((cur (or (gethash name emacs-android-widget--up-offsets) 0)))
          (puthash name (+ cur (max 1 emacs-android-widget-page-up-lines))
                   emacs-android-widget--up-offsets))
        (setq open-emacs nil))
       ((equal action "open")
        (let ((on-open (plist-get spec :on-open)))
          (if (functionp on-open)
              (let ((res (funcall on-open)))
                (setq open-emacs
                      (if (and (proper-list-p res)
                               (plist-member res :open-emacs))
                          (plist-get res :open-emacs)
                        t)))
            (emacs-android-widget--default-open-buffer spec)
            (setq open-emacs t))))
       ((and (stringp action) (not (string-empty-p action)))
        (when-let* ((act (cl-find-if
                          (lambda (a) (equal (plist-get a :id) action))
                          (plist-get spec :actions))))
          (let* ((handler (plist-get act :handler))
                 (default-open (plist-get act :open-emacs))
                 (res (when (functionp handler) (funcall handler))))
            (setq open-emacs
                  (if (and (proper-list-p res)
                           (plist-member res :open-emacs))
                      (plist-get res :open-emacs)
                    default-open)))))
       ((and (integerp line) (> line 0))
        (let ((on-tap (plist-get spec :on-tap)))
          (if (functionp on-tap)
              (let* ((source (emacs-android-widget--resolve-buffer spec))
                     (line-text
                      (cond
                       ((bufferp source)
                        (with-current-buffer source
                          (save-excursion
                            (let ((min-line (line-number-at-pos (point-min) t)))
                              (goto-char (point-min))
                              (forward-line (max 0 (- line min-line)))
                              (buffer-substring-no-properties
                               (line-beginning-position)
                               (line-end-position))))))
                       ((stringp source)
                        (let ((s (nth (1- line) (split-string source "\n"))))
                          (and s (substring-no-properties s))))))
                     (res (funcall on-tap line line-text)))
                (setq open-emacs
                      (if (and (proper-list-p res)
                               (plist-member res :open-emacs))
                          (plist-get res :open-emacs)
                        (and res t))))
            (emacs-android-widget--default-open-buffer spec line)
            (setq open-emacs t)))))))
    `((ok . t)
      (openEmacs . ,(if open-emacs t :json-false))
      (snapshot . ,(emacs-android-widget-snapshot name theme)))))

;;; Push Refresh to Android (/events stream + optional termux-am broadcast)

(defun emacs-android-widget--find-broadcast-program ()
  "Return the command used to send Android broadcasts, or nil."
  (or emacs-android-widget-broadcast-program
      (and (eq system-type 'android)
           (executable-find "termux-am"))))

(defun emacs-android-widget--send-broadcast-now (&optional name)
  "Send an asynchronous Android broadcast requesting widget refresh.
When NAME is non-nil, hint that only widget NAME changed."
  (when-let* ((prog (emacs-android-widget--find-broadcast-program)))
    (let* ((component (format "%s/.EmacsWidgetProvider"
                              emacs-android-widget-android-package))
           (args (append (list "broadcast"
                               "-n" component
                               "-a" emacs-android-widget-broadcast-action)
                         (when (stringp name)
                           (list "--es" "widget" name)))))
      (ignore-errors
        (apply #'start-process "emacs-android-widget-broadcast" nil prog args)))))

(defun emacs-android-widget--push-event-clients (&optional name closing)
  "Write a refresh NDJSON line to all connected `/events' clients.
When NAME is a string, include it as the target widget name.  When
CLOSING is non-nil, signal that Emacs is exiting."
  (let* ((json-encoding-pretty-print nil)
         (clock-info (unless closing (emacs-android-widget--org-clock-info)))
         (payload `((event . "refresh")
                    ,@(when (stringp name) `((widget . ,name)))
                    ,@(when closing `((closing . t)))
                    (orgClock . ,clock-info)))
         (line (concat (encode-coding-string (json-encode payload) 'utf-8) "\n"))
         (alive nil))
    (dolist (p emacs-android-widget--event-clients)
      (when (process-live-p p)
        (condition-case nil
            (progn
              (process-send-string p line)
              (push p alive))
          (error
           (ignore-errors (delete-process p))))))
    (setq emacs-android-widget--event-clients (nreverse alive))))

(defun emacs-android-widget--notify-now (&optional name closing)
  "Notify Android immediately via `/events' stream and optional `termux-am'.
When NAME is a string, target that widget; otherwise notify all widgets.
When CLOSING is non-nil, mark the event as a final shutdown push."
  (if (stringp name)
      (remhash name emacs-android-widget--up-offsets)
    (clrhash emacs-android-widget--up-offsets))
  (emacs-android-widget--record-buffer-state)
  (when (null name)
    (emacs-android-widget--record-clock-state))
  (emacs-android-widget--push-event-clients name closing)
  (emacs-android-widget--send-broadcast-now name))

(defun emacs-android-widget--current-buffer-state ()
  "Return (BUFFER MODIFIED-TICK WINDOW-START) for the selected window."
  (let* ((win (selected-window))
         (buf (window-buffer win)))
    (when (buffer-live-p buf)
      (list buf (buffer-chars-modified-tick buf) (window-start win)))))

(defun emacs-android-widget--record-buffer-state ()
  "Record the current visible buffer, modified tick, and scroll position."
  (when-let* ((state (emacs-android-widget--current-buffer-state)))
    (setq emacs-android-widget--last-buffer-state state)))

(defun emacs-android-widget--current-clock-state ()
  "Return a comparable summary of the active `org-clock', or nil if not clocking."
  (when (and (not emacs-android-widget--closing)
             (fboundp 'org-clocking-p)
             (ignore-errors (org-clocking-p)))
    (list (and (boundp 'org-clock-heading) org-clock-heading)
          (and (boundp 'org-clock-current-task) org-clock-current-task)
          (and (boundp 'org-clock-start-time) org-clock-start-time)
          (and (boundp 'org-clock-effort) org-clock-effort)
          (and (boundp 'org-clock-task-overrun) org-clock-task-overrun t))))

(defun emacs-android-widget--record-clock-state ()
  "Record the current `org-clock' state for idle change detection."
  (setq emacs-android-widget--last-clock-state
        (emacs-android-widget--current-clock-state)))

(defun emacs-android-widget--on-idle ()
  "Push a refresh if the active clock or visible buffer state changed."
  (when (and emacs-android-widget-mode
             emacs-android-widget-auto-refresh-hooks
             (or emacs-android-widget--event-clients
                 (emacs-android-widget--find-broadcast-program)))
    (let ((clock-state (emacs-android-widget--current-clock-state))
          (buf-state (emacs-android-widget--current-buffer-state)))
      (cond
       ((not (equal clock-state emacs-android-widget--last-clock-state))
        (emacs-android-widget--notify-now nil))
       ((and buf-state (not (equal buf-state emacs-android-widget--last-buffer-state)))
        (emacs-android-widget--notify-now "default"))))))

;;;###autoload
(defun emacs-android-widget-refresh (&optional name immediate)
  "Notify the Android companion app to refresh widget NAME (or all widgets).
Unless IMMEDIATE is non-nil, rapid calls are debounced by
`emacs-android-widget-refresh-debounce' seconds."
  (interactive)
  (let ((key (cond ((null name) nil)
                   ((symbolp name) (symbol-name name))
                   (t name))))
    (if immediate
        (progn
          (when (null key)
            (when (timerp emacs-android-widget--refresh-timer)
              (cancel-timer emacs-android-widget--refresh-timer)
              (setq emacs-android-widget--refresh-timer nil))
            (setq emacs-android-widget--pending-refresh-names nil))
          (emacs-android-widget--notify-now key))
      (cond
       ((null key) (setq emacs-android-widget--pending-refresh-names 'all))
       ((eq emacs-android-widget--pending-refresh-names 'all) nil)
       (t (cl-pushnew key emacs-android-widget--pending-refresh-names :test #'equal)))
      (when (timerp emacs-android-widget--refresh-timer)
        (cancel-timer emacs-android-widget--refresh-timer))
      (setq emacs-android-widget--refresh-timer
            (run-with-timer
             emacs-android-widget-refresh-debounce
             nil
             #'emacs-android-widget--flush-refresh)))))

(defun emacs-android-widget--flush-refresh ()
  "Flush pending debounced Android widget refresh notifications."
  (setq emacs-android-widget--refresh-timer nil)
  (let ((pending emacs-android-widget--pending-refresh-names))
    (setq emacs-android-widget--pending-refresh-names nil)
    (cond
     ((eq pending 'all)
      (emacs-android-widget--notify-now nil))
     ((listp pending)
      (if (> (length pending) 1)
          (emacs-android-widget--notify-now nil)
        (dolist (name pending)
          (emacs-android-widget--notify-now name)))))))

(defun emacs-android-widget--on-focus-change ()
  "Push a widget refresh when Emacs loses or gains focus."
  (when (and emacs-android-widget-mode
             emacs-android-widget-auto-refresh-hooks)
    (if (not (frame-focus-state))
        (emacs-android-widget-refresh nil t)
      (emacs-android-widget-refresh nil))))

(defun emacs-android-widget--on-after-save ()
  "Push a debounced widget refresh after saving a buffer."
  (when (and emacs-android-widget-mode
             emacs-android-widget-auto-refresh-hooks)
    (emacs-android-widget-refresh)))

(defun emacs-android-widget--on-buffer-change (&rest _)
  "Push a debounced widget refresh when the visible buffer changes."
  (when (and emacs-android-widget-mode
             emacs-android-widget-auto-refresh-hooks)
    (emacs-android-widget-refresh "default")))

(defun emacs-android-widget--on-clock-change ()
  "Push an immediate refresh for all widgets when the active `org-clock' changes."
  (when (and emacs-android-widget-mode
             emacs-android-widget-auto-refresh-hooks)
    (emacs-android-widget-refresh nil t)))

(defun emacs-android-widget--on-kill-emacs ()
  "Push a final widget refresh and briefly serve the fetch before Emacs exits."
  (when (and emacs-android-widget-mode
             emacs-android-widget-auto-refresh-hooks
             (process-live-p emacs-android-widget--server)
             (or emacs-android-widget--event-clients
                 (emacs-android-widget--find-broadcast-program)))
    (let ((emacs-android-widget--closing t)
          (before emacs-android-widget--served-counter)
          (deadline (+ (float-time) 0.8))
          (quiet-deadline nil))
      (emacs-android-widget--notify-now nil t)
      (while (and (< (float-time) deadline)
                  (or (= emacs-android-widget--served-counter before)
                      (and quiet-deadline (< (float-time) quiet-deadline))))
        (let ((prev emacs-android-widget--served-counter))
          (accept-process-output nil 0.03)
          (when (> emacs-android-widget--served-counter prev)
            (setq quiet-deadline (+ (float-time) 0.12))))))))

;;; Minimal Loopback HTTP/1.1 Server

(defun emacs-android-widget--parse-query (query)
  "Parse URL QUERY string into an alist of decoded (KEY . VALUE) pairs."
  (when (and query (not (string-empty-p query)))
    (mapcar (lambda (pair)
              (let ((parts (split-string pair "=")))
                (cons (url-unhex-string (car parts) t)
                      (url-unhex-string (mapconcat #'identity (cdr parts) "=") t))))
            (split-string query "&" t))))

(defun emacs-android-widget--authorized-p (headers)
  "Return non-nil if request HEADERS satisfy `emacs-android-widget-token'."
  (if (or (null emacs-android-widget-token)
          (string-empty-p emacs-android-widget-token))
      t
    (let ((auth (cdr (assoc-string "authorization" headers t))))
      (and (stringp auth)
           (string= auth (concat "Bearer " emacs-android-widget-token))))))

(defun emacs-android-widget--send-json (proc status data)
  "Send HTTP response with STATUS string and JSON-encoded DATA to PROC."
  (when (process-live-p proc)
    (let* ((json-encoding-pretty-print nil)
           (body (encode-coding-string (json-encode data) 'utf-8))
           (resp (concat (format "HTTP/1.1 %s\r\n" status)
                         "Content-Type: application/json; charset=utf-8\r\n"
                         (format "Content-Length: %d\r\n" (string-bytes body))
                         "Cache-Control: no-store\r\n"
                         "Connection: close\r\n\r\n"
                         body)))
      (process-send-string proc resp)
      (delete-process proc))))

(defun emacs-android-widget--attach-event-client (proc)
  "Upgrade PROC to a long-lived NDJSON `/events' push subscriber."
  (when (process-live-p proc)
    (set-process-filter proc #'ignore)
    (set-process-sentinel
     proc
     (lambda (p _ev)
       (setq emacs-android-widget--event-clients
             (delq p emacs-android-widget--event-clients))))
    ;; Cap subscriber count so stale connections can never accumulate.
    (while (>= (length emacs-android-widget--event-clients) 8)
      (let ((oldest (car (last emacs-android-widget--event-clients))))
        (setq emacs-android-widget--event-clients
              (delq oldest emacs-android-widget--event-clients))
        (ignore-errors (delete-process oldest))))
    (push proc emacs-android-widget--event-clients)
    (let* ((json-encoding-pretty-print nil)
           (hello (encode-coding-string
                   (json-encode `((event . "connected")
                                  (orgClock . ,(emacs-android-widget--org-clock-info))))
                   'utf-8)))
      (process-send-string
       proc
       (concat "HTTP/1.1 200 OK\r\n"
               "Content-Type: application/x-ndjson; charset=utf-8\r\n"
               "Cache-Control: no-store\r\n"
               "Connection: keep-alive\r\n\r\n"
               hello "\n")))))

(defun emacs-android-widget--dispatch-http (proc method target headers body)
  "Dispatch a parsed HTTP request on PROC.
METHOD is the HTTP verb, TARGET is the request path and query string,
HEADERS is an alist of lowercased header names, and BODY is the decoded
UTF-8 request body string."
  (let* ((qpos (string-search "?" target))
         (path (if qpos (substring target 0 qpos) target))
         (query-str (when qpos (substring target (1+ qpos))))
         (query (emacs-android-widget--parse-query query-str)))
    (condition-case err
        (cond
         ((and (equal method "GET") (equal path "/health"))
          (emacs-android-widget--send-json
           proc "200 OK"
           `((ok . t)
             (emacs . ,emacs-version)
             (widgets . ,(vconcat (emacs-android-widget-list-names))))))
         ((not (emacs-android-widget--authorized-p headers))
          (emacs-android-widget--send-json
           proc "401 Unauthorized"
           `((ok . :json-false) (error . "unauthorized"))))
         ((and (equal method "GET") (equal path "/events"))
          (emacs-android-widget--attach-event-client proc))
         ((and (equal method "GET") (equal path "/widget"))
          (let ((name (or (cdr (assoc "name" query)) "default"))
                (theme (cdr (assoc "theme" query))))
            (remhash name emacs-android-widget--up-offsets)
            (setq emacs-android-widget--served-counter
                  (1+ emacs-android-widget--served-counter))
            (emacs-android-widget--send-json
             proc "200 OK"
             (emacs-android-widget-snapshot name theme))))
         ((and (equal method "POST") (equal path "/tap"))
          (let* ((json-object-type 'alist)
                 (json-array-type 'list)
                 (json-key-type 'symbol)
                 (payload (if (string-empty-p (string-trim body))
                              nil
                            (json-read-from-string body))))
            (emacs-android-widget--send-json
             proc "200 OK"
             (emacs-android-widget--handle-tap payload))))
         (t
          (emacs-android-widget--send-json
           proc "404 Not Found"
           `((ok . :json-false) (error . "not_found")))))
      (json-error
       (emacs-android-widget--send-json
        proc "400 Bad Request"
        `((ok . :json-false) (error . ,(error-message-string err)))))
      (error
       (emacs-android-widget--send-json
        proc "500 Internal Server Error"
        `((ok . :json-false) (error . ,(error-message-string err))))))))

(defun emacs-android-widget--client-filter (proc chunk)
  "Accumulate HTTP CHUNK on client PROC and dispatch when complete."
  (let ((buf (concat (or (process-get proc :rx-buf) "") chunk)))
    (process-put proc :rx-buf buf)
    (if (> (string-bytes buf) 131072)
        (progn
          (process-put proc :rx-buf nil)
          (emacs-android-widget--send-json
           proc "413 Payload Too Large"
           `((ok . :json-false) (error . "payload_too_large"))))
      (when-let* ((sep (string-match "\r\n\r\n" buf)))
        (let* ((header-part (substring buf 0 sep))
               (body-part (substring buf (+ sep 4)))
               (lines (split-string header-part "\r\n"))
               (req-line (split-string (car lines) " "))
               (method (nth 0 req-line))
               (target (nth 1 req-line)))
          (if (or (null method) (string-empty-p method)
                  (null target) (string-empty-p target))
              (progn
                (process-put proc :rx-buf nil)
                (emacs-android-widget--send-json
                 proc "400 Bad Request"
                 `((ok . :json-false) (error . "bad_request"))))
            (let* ((headers
                    (delq nil
                          (mapcar (lambda (h)
                                    (when (string-match
                                           "\\`\\([^:]+\\):[ \t]*\\(.*\\)\\'" h)
                                      (cons (downcase (match-string 1 h))
                                            (string-trim (match-string 2 h)))))
                                  (cdr lines))))
                   (content-length (max 0 (string-to-number
                                           (or (cdr (assoc "content-length" headers))
                                               "0")))))
              (when (>= (string-bytes body-part) content-length)
                (let ((body (decode-coding-string
                             (substring body-part 0
                                        (min (length body-part) content-length))
                             'utf-8)))
                  (process-put proc :rx-buf nil)
                  (emacs-android-widget--dispatch-http
                   proc method target headers body))))))))))

(defun emacs-android-widget--start-server ()
  "Start the loopback HTTP server if not already running."
  (unless (and emacs-android-widget--server
               (process-live-p emacs-android-widget--server))
    (setq emacs-android-widget--server
          (make-network-process
           :name "emacs-android-widget-server"
           :server t
           :host emacs-android-widget-host
           :service emacs-android-widget-port
           :family 'ipv4
           :coding 'binary
           :noquery t
           :filter #'emacs-android-widget--client-filter
           :sentinel #'ignore))))

(defun emacs-android-widget--stop-server ()
  "Stop the loopback HTTP server, close event clients, and cancel timers."
  (when (timerp emacs-android-widget--refresh-timer)
    (cancel-timer emacs-android-widget--refresh-timer)
    (setq emacs-android-widget--refresh-timer nil))
  (when (timerp emacs-android-widget--idle-timer)
    (cancel-timer emacs-android-widget--idle-timer)
    (setq emacs-android-widget--idle-timer nil))
  (setq emacs-android-widget--pending-refresh-names nil)
  (dolist (p emacs-android-widget--event-clients)
    (ignore-errors (delete-process p)))
  (setq emacs-android-widget--event-clients nil)
  (when (and emacs-android-widget--server
             (process-live-p emacs-android-widget--server))
    (delete-process emacs-android-widget--server))
  (setq emacs-android-widget--server nil))

;;;###autoload
(define-minor-mode emacs-android-widget-mode
  "Global minor mode serving live Emacs buffer views to the Android widget."
  :global t
  :lighter " EAW"
  :group 'emacs-android-widget
  (if emacs-android-widget-mode
      (progn
        (emacs-android-widget--start-server)
        (emacs-android-widget--record-buffer-state)
        (emacs-android-widget--record-clock-state)
        (setq emacs-android-widget--idle-timer
              (run-with-idle-timer 1.5 t #'emacs-android-widget--on-idle))
        (add-hook 'after-save-hook #'emacs-android-widget--on-after-save)
        (add-hook 'kill-emacs-hook #'emacs-android-widget--on-kill-emacs)
        (add-hook 'window-buffer-change-functions
                  #'emacs-android-widget--on-buffer-change)
        (add-hook 'org-clock-in-hook #'emacs-android-widget--on-clock-change)
        (add-hook 'org-clock-out-hook #'emacs-android-widget--on-clock-change)
        (add-hook 'org-clock-cancel-hook #'emacs-android-widget--on-clock-change)
        (add-function :after after-focus-change-function
                      #'emacs-android-widget--on-focus-change))
    (remove-hook 'after-save-hook #'emacs-android-widget--on-after-save)
    (remove-hook 'kill-emacs-hook #'emacs-android-widget--on-kill-emacs)
    (remove-hook 'window-buffer-change-functions
                 #'emacs-android-widget--on-buffer-change)
    (remove-hook 'org-clock-in-hook #'emacs-android-widget--on-clock-change)
    (remove-hook 'org-clock-out-hook #'emacs-android-widget--on-clock-change)
    (remove-hook 'org-clock-cancel-hook #'emacs-android-widget--on-clock-change)
    (remove-function after-focus-change-function
                     #'emacs-android-widget--on-focus-change)
    (emacs-android-widget--stop-server)))

(provide 'emacs-android-widget)
;;; emacs-android-widget.el ends here
