;;; -*- lexical-binding: t -*-

;; Log third-party native-comp warnings to *Warnings* without popping it up.
(setq native-comp-async-report-warnings-errors 'silent)

;; Make emacs on Android work with Termux
(when (eq system-type 'android)
  (setenv "PATH"
          (format
           "%s:%s:%s"
           "/data/data/org.gnu.emacs/files/bin/"
           "/data/data/com.termux/files/usr/bin"
           (getenv "PATH")))
  (push "/data/data/org.gnu.emacs/files/bin" exec-path)
  (push "/data/data/com.termux/files/usr/bin" exec-path))

;; Inherit login shell environment and PATH on macOS GUI / daemon.
;; Prebuilt Emacs.app bundles (e.g. Homebrew cask) don't bake PATH into Info.plist.
(when (and (eq system-type 'darwin)
           (or initial-window-system (daemonp)))
  (let* ((shell (or (getenv "SHELL") "/bin/bash"))
         (sentinel "__EMACS_ENV_START__")
         (output (with-temp-buffer
                   (when (zerop (call-process shell nil '(t nil) nil
                                              "-l" "-c"
                                              (format "printf '%s' && env -0" sentinel)))
                     (buffer-string)))))
    (when (and output (string-match (regexp-quote sentinel) output))
      (dolist (entry (split-string (substring output (match-end 0)) "\0" t))
        (let ((pos (string-search "=" entry)))
          (when pos
            (let ((name (substring entry 0 pos))
                  (val (substring entry (1+ pos))))
              ;; Preserve Emacs/AppKit-managed vars (e.g. LIBRARY_PATH for libgccjit)
              (unless (member name '("_" "SHLVL" "PWD" "OLDPWD" "PS1"
                                     "LIBRARY_PATH" "TERM" "TERMCAP"))
                (setenv name val))))))
      (let ((path (getenv "PATH")))
        (when (and path (> (length path) 0))
          (setq exec-path (delete-dups (append (parse-colon-path path) exec-path))))))))
