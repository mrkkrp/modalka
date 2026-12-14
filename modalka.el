;;; modalka.el --- Modal editing your way -*- lexical-binding: t; -*-
;;
;; Copyright © 2015–present Mark Karpov <markkarpov92@gmail.com>
;;
;; Author: Mark Karpov <markkarpov92@gmail.com>
;; URL: https://github.com/mrkkrp/modalka
;; Version: 0.3.0
;; Package-Requires: ((emacs "24.4"))
;; Keywords: convenience
;;
;; This file is not part of GNU Emacs.
;;
;; This program is free software: you can redistribute it and/or modify it
;; under the terms of the GNU General Public License as published by the
;; Free Software Foundation, either version 3 of the License, or (at your
;; option) any later version.
;;
;; This program is distributed in the hope that it will be useful, but
;; WITHOUT ANY WARRANTY; without even the implied warranty of
;; MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE. See the GNU General
;; Public License for more details.
;;
;; You should have received a copy of the GNU General Public License along
;; with this program. If not, see <http://www.gnu.org/licenses/>.

;;; Commentary:

;; This is a building kit to help switch to modal editing in Emacs.
;;
;; More information is available in the README.md file.

;;; Code:

(require 'cl-lib)
(require 'quail)

(defgroup modalka nil
  "Modal editing your way."
  :group  'editing
  :tag    "Modalka"
  :prefix "modalka-"
  :link   '(url-link :tag "GitHub" "https://github.com/mrkkrp/modalka"))

(defcustom modalka-cursor-type t
  "The cursor type to use in `modalka-mode'.

See the description of `cursor-type' for more information, this
variable should follow the same conventions."
  :tag "Cursor type"
  :type '(choice
          (const :tag "use the cursor specified for the frame" t)
          (const :tag "don't display a cursor" nil)
          (const :tag "display a filled box cursor" box)
          (const :tag "display a hollow box cursor" hollow)
          (const :tag "display a vertical bar cursor with default width" bar)
          (cons  :tag "display a vertical bar cursor with given width"
                 (const bar) (integer :tag "width of cursor"))
          (const :tag "display a horizontal bar cursor with default height" hbar)
          (cons  :tag "display a horizontal bar cursor with given height"
                 (const hbar) (integer :tag "height of cursor"))))

;;;###autoload
(defcustom modalka-excluded-modes nil
  "A list of major modes in which `modalka-mode' should not be activated.

This variable is considered when Modalka is enabled globally via
`modalka-global-mode'."
  :tag  "Excluded modes"
  :type '(repeat :tag "Major modes to exclude" symbol))

(define-obsolete-variable-alias 'modalka-mode-map 'modalka-map "0.2.0")

(defvar modalka-map (make-sparse-keymap)
  "This is the mode map that is used to translate your commands.")

(defvar modalka--emulation-alist `((modalka-mode . ,modalka-map))
  "The entry that registers `modalka-map' in `emulation-mode-map-alists'.

This makes the bindings of `modalka-map' take precedence over the
bindings of all other minor modes and of the major mode.")

(add-to-list 'emulation-mode-map-alists 'modalka--emulation-alist)

(defun modalka--target-binding (target-key)
  "Return the binding of TARGET-KEY for use as a translation.

If TARGET-KEY is unbound, return `ignore' named after TARGET-KEY so
that the translated key neither falls through to other key maps nor
looks anonymous in tools like `which-key'."
  (let ((binding (key-binding target-key nil t)))
    (if (memq binding '(nil undefined))
        (cons (key-description target-key) #'ignore)
      binding)))

;;;###autoload
(defun modalka-define-key (actual-key target-key)
  "Register translation from ACTUAL-KEY to TARGET-KEY.

The translation is resolved on every key press, so ACTUAL-KEY runs
whatever TARGET-KEY is bound to at that moment, prefix keys included."
  (define-key
    modalka-map
    actual-key
    `(menu-item ,(key-description target-key)
                ,target-key
                :filter modalka--target-binding)))

;;;###autoload
(defun modalka-define-kbd (actual-kbd target-kbd)
  "Register translation from ACTUAL-KBD to TARGET-KBD.

The arguments are accepted in the format that is used for saving
keyboard macros (see `edmacro-mode')."
  (modalka-define-key (kbd actual-kbd) (kbd target-kbd)))

;;;###autoload
(defun modalka-remove-key (key)
  "Unregister translation from KEY."
  (define-key modalka-map key nil))

;;;###autoload
(defun modalka-remove-kbd (kbd)
  "Unregister translation from KBD.

The arguments are accepted in the format that is used for saving
keyboard macros (see `edmacro-mode')."
  (modalka-remove-key (kbd kbd)))

;; NOTE There is no `:keymap' here because `modalka-map' is activated through
;; `emulation-mode-map-alists'.  `define-minor-mode' still registers the map
;; in `minor-mode-map-alist' on its own, because the obsolete alias makes the
;; conventionally named `modalka-mode-map' bound.  That extra entry is
;; harmless: it holds the very same keymap, is guarded by the very same
;; variable, and is only ever consulted after the emulation entry.

;;;###autoload
(define-minor-mode modalka-mode
  "Toggle `modalka-mode'.

With a prefix argument ARG, enable `modalka-mode' if ARG is
positive, and disable it otherwise.  If called from Lisp, enable
the mode if ARG is omitted or NIL, and toggle it if ARG is
`toggle'.

This minor mode sets up translation of key bindings according to
a configuration created previously with `modalka-define-key' and
`modalka-define-kbd'."
  :init-value nil
  :lighter "↑"
  (setq-local cursor-type
              (if modalka-mode
                  modalka-cursor-type
                (default-value 'cursor-type))))

(defun modalka--maybe-activate ()
  "Activate `modalka-mode' in the current buffer if it is allowed.

The function does not activate the mode in the minibuffer or if the
major mode is in `modalka-excluded-modes'.

This is used by `modalka-global-mode'."
  (unless (or (minibufferp)
              (member major-mode modalka-excluded-modes))
    (modalka-mode 1)))

;;;###autoload
(define-globalized-minor-mode modalka-global-mode
  modalka-mode
  modalka--maybe-activate)

(defun modalka--input-function-advice (fnc key)
  "Call FNC with KEY as an argument only when `modalka-mode' is disabled.

Otherwise use `list'."
  (funcall (if modalka-mode #'list fnc) key))

(advice-add 'quail-input-method :around #'modalka--input-function-advice)

(provide 'modalka)

;;; modalka.el ends here
