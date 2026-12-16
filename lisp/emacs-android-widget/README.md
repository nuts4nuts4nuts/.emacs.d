# emacs-android-widget

Mirror live Emacs buffers (with text faces, line numbers, scroll synchronization, push refreshes, and tap actions) to an Android home-screen widget over loopback HTTP.

## Requirements

- GNU Emacs 29.1 or newer
- Emacs Buffer Widget Android companion app (`com.emacsandroidwidget`)
- Optional on Android: `termux-am` for broadcast-triggered refreshes in addition to the `/events` NDJSON push stream

## Installation

### From this directory (`use-package`)

```elisp
(use-package emacs-android-widget
  :ensure nil
  :load-path "lisp/emacs-android-widget"
  :demand t
  :config
  (emacs-android-widget-mode 1))
```

### As an installed `package.el` package

```elisp
M-x package-install-file RET ~/.emacs.d/lisp/emacs-android-widget/emacs-android-widget.el RET
```

## Quick Start

Enable the global minor mode:

```elisp
(emacs-android-widget-mode 1)
```

Out of the box:

- Widget name `"default"` mirrors your currently selected Emacs window's buffer (including its visible scroll position).
- Any existing buffer name (for example `"*Org Agenda*"` or `"inbox.org"`) can be mirrored directly when `emacs-android-widget-allow-any-buffer` is non-nil.

## Custom Widgets

Use `emacs-android-widget-define` to configure custom sources, presentation, header buttons, and tap handlers:

```elisp
(emacs-android-widget-define "agenda"
  :buffer "*Org Agenda*"
  :title "Agenda"
  :font-size 13.0
  :line-numbers nil
  :preserve-colors 'auto
  :tap-mode 'inline
  :on-tap (lambda (line _text)
            (when-let* ((buf (get-buffer "*Org Agenda*")))
              (with-current-buffer buf
                (goto-char (point-min))
                (forward-line (1- line))
                (org-agenda-todo)))
            '(:open-emacs nil))
  :actions (list (list :id "refresh"
                       :label "↻"
                       :open-emacs nil
                       :handler (lambda ()
                                  (when-let* ((buf (get-buffer "*Org Agenda*")))
                                    (with-current-buffer buf
                                      (org-agenda-redo-all)))))))
```

### Options for `emacs-android-widget-define`

| Keyword | Description |
| --- | --- |
| `:buffer` | Buffer object, buffer name string, or 0-arg function returning a buffer. |
| `:generator` | 0-arg function returning a buffer or (optionally propertized) string. |
| `:title` | Header title string or 0-arg function (defaults to buffer name). |
| `:subtitle` | Subtitle string or 0-arg function (defaults to current `HH:MM`). |
| `:monospace` | Non-nil to render in monospace font. |
| `:font-size` | Font size in Android `sp`. |
| `:line-numbers` | Non-nil to display line numbers. |
| `:max-lines` | Maximum lines sent per snapshot (`nil` for unlimited). |
| `:preserve-colors` | `'auto`, `t`, or `nil` (see `emacs-android-widget-default-preserve-colors`). |
| `:sync-position` | Non-nil (default) to start at Emacs's visible `window-start`. |
| `:tap-mode` | `'open` (may launch Emacs) or `'inline` (stays in background). |
| `:on-tap` | `(lambda (line text) ...)` returning `(:open-emacs t\|nil)` or a boolean. |
| `:on-open` | 0-arg function invoked when tapping the widget header title. |
| `:actions` | List of header buttons: `(:id STR :label STR :handler FN :open-emacs BOOL)`. |

## Customization

All user options are under `M-x customize-group RET emacs-android-widget RET`:

- `emacs-android-widget-host` (default `"127.0.0.1"`)
- `emacs-android-widget-port` (default `18765`)
- `emacs-android-widget-token` (default `nil`; generate one with `M-x emacs-android-widget-generate-token`)
- `emacs-android-widget-max-lines` (default `5000`)
- `emacs-android-widget-max-line-length` (default `400`)
- `emacs-android-widget-page-up-lines` (default `30`)
- `emacs-android-widget-allow-any-buffer` (default `t`)
- `emacs-android-widget-default-monospace` (default `t`)
- `emacs-android-widget-default-font-size` (default `12.5`)
- `emacs-android-widget-default-preserve-colors` (default `'auto`)
- `emacs-android-widget-broadcast-program` (default `nil`)
- `emacs-android-widget-android-package` (default `"com.emacsandroidwidget"`)
- `emacs-android-widget-broadcast-action` (default `"com.emacsandroidwidget.ACTION_REFRESH"`)
- `emacs-android-widget-refresh-debounce` (default `0.6`)
- `emacs-android-widget-auto-refresh-hooks` (default `t`)

## Loopback HTTP Endpoints

| Method & Path | Auth | Description |
| --- | --- | --- |
| `GET /health` | None | Health check returning Emacs version and registered widget names. |
| `GET /widget?name=NAME&theme=light\|dark` | Bearer (if set) | Returns serialized JSON snapshot for `NAME`. |
| `POST /tap` | Bearer (if set) | Dispatches line taps, header open, scroll-up, or custom actions. |
| `GET /events` | Bearer (if set) | Long-lived NDJSON push stream emitting `{"event":"refresh",...}` lines. |

## Development & Testing

Run byte-compilation and the ERT test suite from the package directory:

```sh
emacs --batch -L . \
  --eval '(setq byte-compile-error-on-warn t)' \
  -f batch-byte-compile emacs-android-widget.el

emacs --batch -L . -l emacs-android-widget-test.el \
  -f ert-run-tests-batch-and-exit
```

## License

GPL-3.0-or-later. See [LICENSE](LICENSE).
