;;; modalka-test.el --- Tests for Modalka -*- lexical-binding: t; -*-
;;
;; Copyright © 2015–present Mark Karpov <markkarpov92@gmail.com>
;;
;; Author: Mark Karpov <markkarpov92@gmail.com>
;; URL: https://github.com/mrkkrp/modalka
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

;;; Code:

(require 'modalka)

(define-derived-mode modalka-test-mode fundamental-mode "Modalka-Test"
  "Major mode for testing `modalka-global-mode'.")

(defvar modalka-test-minor-mode-map
  (let ((map (make-sparse-keymap)))
    (define-key map (kbd "n") #'forward-word)
    map)
  "Key map of `modalka-test-minor-mode'.")

(define-minor-mode modalka-test-minor-mode
  "Minor mode that competes with `modalka-map' for the key n."
  :keymap modalka-test-minor-mode-map)

(defmacro modalka-test-with-buffer (text &rest body)
  "Evaluate BODY in a fresh buffer that contains TEXT.

The buffer is shown in the selected window, so keyboard macros run
in it, point is at its beginning, and it has an empty local key
map.  `modalka-map' is emptied before and after BODY."
  (declare (indent 1))
  (let ((buffer (make-symbol "buffer")))
    `(let ((,buffer (generate-new-buffer "*modalka-test*")))
       (setcdr modalka-map nil)
       (unwind-protect
           (save-window-excursion
             (switch-to-buffer ,buffer)
             (use-local-map (make-sparse-keymap))
             (insert ,text)
             (goto-char (point-min))
             ,@body)
         (setcdr modalka-map nil)
         (kill-buffer ,buffer)))))

(defvar modalka-test--commands nil
  "Commands recorded by `modalka-test-execute', most recent first.")

(defun modalka-test--record-command ()
  "Push `this-command' onto `modalka-test--commands'."
  (when this-command
    (push this-command modalka-test--commands)))

(defun modalka-test-execute (keys)
  "Execute KEYS in `kbd' format and return the commands they ran."
  (let ((modalka-test--commands nil))
    (add-hook 'post-command-hook #'modalka-test--record-command)
    (unwind-protect
        (execute-kbd-macro (kbd keys))
      (remove-hook 'post-command-hook #'modalka-test--record-command))
    (reverse modalka-test--commands)))

;; `modalka-define-key'

(ert-deftest modalka-define-key/target-command ()
  (modalka-test-with-buffer ""
    (modalka-define-key (kbd "n") (kbd "C-n"))
    (modalka-mode 1)
    (should (eq (key-binding (kbd "n")) #'next-line))))

(ert-deftest modalka-define-key/mode-disabled ()
  (modalka-test-with-buffer ""
    (modalka-define-key (kbd "n") (kbd "C-n"))
    (should (eq (key-binding (kbd "n")) #'self-insert-command))))

(ert-deftest modalka-define-key/target-rebinding ()
  (modalka-test-with-buffer ""
    (local-set-key (kbd "C-c a") #'forward-char)
    (modalka-define-key (kbd "a") (kbd "C-c a"))
    (modalka-mode 1)
    (should (eq (key-binding (kbd "a")) #'forward-char))
    (local-set-key (kbd "C-c a") #'backward-char)
    (should (eq (key-binding (kbd "a")) #'backward-char))))

(ert-deftest modalka-define-key/buffer-local-target ()
  (modalka-test-with-buffer ""
    (local-set-key (kbd "C-c a") #'forward-char)
    (modalka-define-key (kbd "a") (kbd "C-c a"))
    (modalka-mode 1)
    (with-temp-buffer
      (use-local-map (make-sparse-keymap))
      (local-set-key (kbd "C-c a") #'backward-char)
      (modalka-mode 1)
      (should (eq (key-binding (kbd "a")) #'backward-char)))
    (should (eq (key-binding (kbd "a")) #'forward-char))))

(ert-deftest modalka-define-key/prefix-target ()
  (modalka-test-with-buffer ""
    (local-set-key (kbd "C-c p q") #'forward-word)
    (modalka-define-key (kbd "x") (kbd "C-x"))
    (modalka-define-key (kbd "p") (kbd "C-c p"))
    (modalka-mode 1)
    (should (eq (key-binding (kbd "x C-s")) #'save-buffer))
    (should (eq (key-binding (kbd "p q")) #'forward-word))
    (should (equal (modalka-test-execute "x h") '(mark-whole-buffer)))))

(ert-deftest modalka-define-key/sequence ()
  (modalka-test-with-buffer "foo"
    (modalka-define-key (kbd "g g") (kbd "M->"))
    (modalka-mode 1)
    (should (eq (key-binding (kbd "g g")) #'end-of-buffer))
    (should (equal (modalka-test-execute "g g") '(end-of-buffer)))
    (should (eobp))))

(ert-deftest modalka-define-key/unbound-target ()
  (modalka-test-with-buffer "foo"
    (modalka-define-key (kbd "q") (kbd "C-c z"))
    (modalka-mode 1)
    (should (eq (key-binding (kbd "q")) #'ignore))
    (modalka-test-execute "q")
    (should (equal (buffer-string) "foo"))))

(ert-deftest modalka-define-key/undefined-target ()
  (modalka-test-with-buffer "foo"
    (local-set-key (kbd "C-c u") #'undefined)
    (modalka-define-key (kbd "u") (kbd "C-c u"))
    (modalka-mode 1)
    (should (eq (key-binding (kbd "u")) #'ignore))
    (modalka-test-execute "u")
    (should (equal (buffer-string) "foo"))))

(ert-deftest modalka-define-key/menu-item-name ()
  (modalka-test-with-buffer ""
    (modalka-define-key (kbd "n") (kbd "C-n"))
    (should (equal (nth 1 (cdr (assq ?n modalka-map))) "C-n"))))

(ert-deftest modalka-define-key/this-command ()
  (modalka-test-with-buffer "foo\nbar\n"
    (modalka-define-key (kbd "n") (kbd "C-n"))
    (modalka-mode 1)
    (should (equal (modalka-test-execute "n") '(next-line)))
    (should (= (line-number-at-pos) 2))))

(ert-deftest modalka-define-key/prefix-argument ()
  (modalka-test-with-buffer "a\nb\nc\nd\n"
    (modalka-define-key (kbd "2") (kbd "C-2"))
    (modalka-define-key (kbd "n") (kbd "C-n"))
    (modalka-mode 1)
    (modalka-test-execute "2 n")
    (should (= (line-number-at-pos) 3))))

(ert-deftest modalka-define-key/insertion-when-disabled ()
  (modalka-test-with-buffer ""
    (modalka-define-key (kbd "n") (kbd "C-n"))
    (modalka-test-execute "n")
    (should (equal (buffer-string) "n"))))

;; `modalka-define-kbd'

(ert-deftest modalka-define-kbd/kbd-format ()
  (modalka-test-with-buffer ""
    (modalka-define-kbd "SPC" "C-SPC")
    (modalka-define-kbd "g g" "M-<")
    (modalka-mode 1)
    (should (eq (key-binding (kbd "SPC")) #'set-mark-command))
    (should (eq (key-binding (kbd "g g")) #'beginning-of-buffer))))

;; `modalka-remove-key'

(ert-deftest modalka-remove-key/removal ()
  (modalka-test-with-buffer ""
    (modalka-define-key (kbd "n") (kbd "C-n"))
    (modalka-define-key (kbd "p") (kbd "C-p"))
    (modalka-remove-key (kbd "n"))
    (modalka-mode 1)
    (should (eq (key-binding (kbd "n")) #'self-insert-command))
    (should (eq (key-binding (kbd "p")) #'previous-line))))

;; `modalka-remove-kbd'

(ert-deftest modalka-remove-kbd/removal ()
  (modalka-test-with-buffer ""
    (modalka-define-kbd "SPC" "C-SPC")
    (modalka-remove-kbd "SPC")
    (modalka-mode 1)
    (should (eq (key-binding (kbd "SPC")) #'self-insert-command))))

;; `modalka-map'

(ert-deftest modalka-map/obsolete-alias ()
  (with-no-warnings
    (should (eq modalka-mode-map modalka-map))))

(ert-deftest modalka-map/direct-binding ()
  (modalka-test-with-buffer ""
    (define-key modalka-map (kbd "Q") #'forward-word)
    (modalka-mode 1)
    (should (eq (key-binding (kbd "Q")) #'forward-word))))

(ert-deftest modalka-map/over-minor-mode ()
  (modalka-test-with-buffer ""
    (modalka-define-key (kbd "n") (kbd "C-n"))
    (modalka-test-minor-mode 1)
    (should (eq (key-binding (kbd "n")) #'forward-word))
    (modalka-mode 1)
    (should (eq (key-binding (kbd "n")) #'next-line))))

(ert-deftest modalka-map/over-major-mode ()
  (modalka-test-with-buffer ""
    (local-set-key (kbd "n") #'forward-word)
    (modalka-define-key (kbd "n") (kbd "C-n"))
    (modalka-mode 1)
    (should (eq (key-binding (kbd "n")) #'next-line))))

(ert-deftest modalka-map/under-overriding-local-map ()
  (modalka-test-with-buffer ""
    (modalka-define-key (kbd "n") (kbd "C-n"))
    (modalka-mode 1)
    (let ((overriding-local-map (make-sparse-keymap)))
      (define-key overriding-local-map (kbd "n") #'forward-word)
      (should (eq (key-binding (kbd "n")) #'forward-word)))))

(ert-deftest modalka-map/under-keymap-property ()
  (let ((map (make-sparse-keymap)))
    (define-key map (kbd "n") #'forward-word)
    (modalka-test-with-buffer (concat (propertize "foo" 'keymap map) "bar")
      (modalka-define-key (kbd "n") (kbd "C-n"))
      (modalka-mode 1)
      (should (eq (key-binding (kbd "n")) #'forward-word))
      (goto-char (point-max))
      (should (eq (key-binding (kbd "n")) #'next-line)))))

;; `modalka-mode'

(ert-deftest modalka-mode/cursor-type ()
  (modalka-test-with-buffer ""
    (let ((modalka-cursor-type 'hbar))
      (modalka-mode 1)
      (should (eq cursor-type 'hbar))
      (should (local-variable-p 'cursor-type))
      (modalka-mode -1)
      (should (eq cursor-type (default-value 'cursor-type))))))

(ert-deftest modalka-mode/buffer-local ()
  (modalka-test-with-buffer ""
    (modalka-define-key (kbd "n") (kbd "C-n"))
    (modalka-mode 1)
    (with-temp-buffer
      (should-not modalka-mode)
      (should (eq (key-binding (kbd "n")) #'self-insert-command)))))

(ert-deftest modalka-mode/input-method ()
  (modalka-test-with-buffer "foo\nbar\n"
    (activate-input-method "russian-computer")
    (modalka-define-key (kbd "n") (kbd "C-n"))
    (modalka-mode 1)
    (should (equal (modalka-test-execute "n") '(next-line)))
    (should (equal (buffer-string) "foo\nbar\n"))
    (modalka-mode -1)
    (modalka-test-execute "n")
    (should (equal (buffer-string) "foo\nтbar\n"))))

;; `modalka-global-mode'

(defmacro modalka-test-with-global-mode (&rest body)
  "Evaluate BODY with `modalka-global-mode' enabled."
  (declare (indent 0))
  `(unwind-protect
       (progn
         (modalka-global-mode 1)
         ,@body)
     (modalka-global-mode -1)))

(ert-deftest modalka-global-mode/activation ()
  (modalka-test-with-global-mode
    (with-temp-buffer
      (modalka-test-mode)
      (should modalka-mode))))

(ert-deftest modalka-global-mode/excluded-modes ()
  (let ((modalka-excluded-modes '(modalka-test-mode)))
    (modalka-test-with-global-mode
      (with-temp-buffer
        (modalka-test-mode)
        (should-not modalka-mode))
      (with-temp-buffer
        (text-mode)
        (should modalka-mode)))))

(ert-deftest modalka-global-mode/minibuffer ()
  (modalka-test-with-global-mode
    (with-current-buffer (window-buffer (minibuffer-window))
      (should (minibufferp))
      (should-not modalka-mode))))

(ert-deftest modalka-global-mode/deactivation ()
  (with-temp-buffer
    (modalka-test-mode)
    (modalka-test-with-global-mode
      (should modalka-mode))
    (should-not modalka-mode)))

(provide 'modalka-test)

;;; modalka-test.el ends here
