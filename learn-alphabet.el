;;; learn-alphabet.el --- Learn language alphabets  -*- lexical-binding: t -*-

;; Copyright © 2024–2026 Alex Kost

;; Author: Alex Kost <alezost@gmail.com>
;; Created: 17 Mar 2024
;; Version: 0.1
;; Package-Requires: ((emacs "29.1"))

;; This program is free software; you can redistribute it and/or modify
;; it under the terms of the GNU General Public License as published by
;; the Free Software Foundation, either version 3 of the License, or
;; (at your option) any later version.
;;
;; This program is distributed in the hope that it will be useful,
;; but WITHOUT ANY WARRANTY; without even the implied warranty of
;; MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE.  See the
;; GNU General Public License for more details.
;;
;; You should have received a copy of the GNU General Public License
;; along with this program.  If not, see <http://www.gnu.org/licenses/>.

;;; Commentary:

;; This package provides a simple interface to learn a language
;; alphabet.  After calling `learn-alphabet' command and selecting a
;; language (currently, Hangul, Hiragana, and Katakana are supported),
;; you will see a buffer with symbol and a minibuffer prompt where you
;; should write this symbol.  If you guess correctly, you can press
;; "SPC" to continue with another symbol.  If your guess is not correct,
;; you will be prompted for this symbol again.  As usual, you can press
;; "C-g" any time to get out of the minibuffer prompt.

;;; Code:

(defgroup learn-alphabet nil
  "Learn various alphabets."
  :group 'tools)

(defgroup learn-alphabet-faces nil
  "Faces for `learn-alphabet-mode'."
  :group 'learn-alphabet
  :group 'faces)

(defface learn-alphabet-current-symbol
  '((t :height 5.0))
  "Face for the current symbol."
  :group 'learn-alphabet-faces)

(defface learn-alphabet-guessed-symbol
  '((t :height 2.0))
  "Face for guessed symbols."
  :group 'learn-alphabet-faces)

(defcustom learn-alphabet-buffer-name "*Learn Alphabet*"
  "Default name of the `learn-alphabet' buffer."
  :type 'string
  :group 'learn-alphabet)

(defcustom learn-alphabet-use-single-buffer t
  "If nil, create a new learn-alphabet buffer for each `learn-alphabet' call.
If non-nil, use only one learn-alphabet buffer."
  :type 'boolean
  :group 'learn-alphabet)

(defcustom learn-alphabet-show-help-message t
  "If nil, do not show help message after the correct guess."
  :type 'boolean
  :group 'learn-alphabet)

(defcustom learn-alphabet-auto-guess t
  "If non-nil, run `learn-alphabet-guess-current-symbol' after showing new symbol."
  :type 'boolean
  :group 'learn-alphabet)

(defvar learn-alphabet-current-alphabet nil
  "Name of the current alphabet for `learn-alphabet-mode'.")

(defvar learn-alphabet-current-symbol nil
  "Current symbol for `learn-alphabet-mode'.")

(defvar learn-alphabet-loaded-input-methods nil
  "List of alphabets with loaded input methods.
This variable is internal for `learn-alphabet-load-input-method'.")

(defvar learn-alphabet-data
  '((hangul   "korean-hangul"     (#xAC00 . #xD7A3))
    (hiragana "japanese-hiragana" (#x3041 . #x3094))
    (katakana "japanese-katakana" (#x30A1 . #x30F6)))
  "List of alphabets for `learn-alphabet'.
Each element of this list has (NAME INPUT-METHOD (START . END) ...) form,
where NAME is the alphabet name, INPUT-METHOD is the input-method used
for this alphabet, and (START . END) is the respecting Unicodes.")

(defun learn-alphabet-get-alphabets ()
  "Return a list of available alphabets."
  (mapcar #'car learn-alphabet-data))

(defun learn-alphabet-get-input-method (alphabet)
  "Return input method for alphabet."
  (cadr (assq alphabet learn-alphabet-data)))

(defun learn-alphabet-get-random-symbol (&optional alphabet)
  "Return random symbol (character) for ALPHABET.
If ALPHABET is not specified, use the current alphabet."
  ;; XXX There maybe several char ranges in `learn-alphabet-current-alphabets'.
  ;; We handle only the first range here.
  (let* ((chars      (nth 2 (assq (or alphabet learn-alphabet-current-alphabet)
                                  learn-alphabet-data)))
         (start-char (car chars))
         (end-char   (cdr chars))
         (char-range (- end-char start-char))
         (char       (+ start-char (random char-range))))
    char))

(defun learn-alphabet-get-buffer (&optional unique)
  "Return buffer for learning alphabets.
The name of the buffer is defined by `learn-alphabet-buffer-name'.
If UNIQUE is non-nil, create a unique buffer."
  (get-buffer-create
   (if unique
       (generate-new-buffer-name learn-alphabet-buffer-name)
     learn-alphabet-buffer-name)))

(defun learn-alphabet-load-input-method (alphabet)
  "Make sure input method for ALPHABET is loaded."
  ;; This function is needed because setting `current-input-method' (in
  ;; `learn-alphabet-guess-current-symbol') does nothing if this input
  ;; method is not loaded yet.
  (unless (memq alphabet learn-alphabet-loaded-input-methods)
    (activate-input-method (learn-alphabet-get-input-method
                            alphabet))
    (activate-input-method nil)
    (push alphabet learn-alphabet-loaded-input-methods)))


;;; UI

(defvar-keymap learn-alphabet-mode-map
  :doc "Keymap containing `learn-alphabet' commands."
  :parent special-mode-map
  "SPC" #'learn-alphabet-show-new-symbol
  "RET" #'learn-alphabet-guess-current-symbol
  "h"   #'learn-alphabet-show-symbol-name)

(define-derived-mode learn-alphabet-mode special-mode "Learn Alphabet"
  "Major mode for learning alphabet.

\\{learn-alphabet-mode-map}"
  (make-local-variable 'learn-alphabet-current-alphabet)
  (make-local-variable 'learn-alphabet-current-symbol)
  (setq buffer-read-only nil))

(defun learn-alphabet-show-new-symbol ()
  "Show new symbol in the current `learn-alphabet' buffer."
  (interactive)
  (erase-buffer)
  (let* ((char (learn-alphabet-get-random-symbol))
         (str  (propertize (char-to-string char)
                           'face 'learn-alphabet-current-symbol)))
    (setq learn-alphabet-current-symbol char)
    (insert str "\n\n"))
  (when learn-alphabet-auto-guess
    (learn-alphabet-guess-current-symbol)))

(defun learn-alphabet-show-symbol-name ()
  "Show the name of the current Unicode symbol."
  (interactive)
  (let ((name (get-char-code-property learn-alphabet-current-symbol
                                      'name)))
    (insert name "\n")))

(defun learn-alphabet-guess-current-symbol ()
  "Read the current symbol from minibuffer and check if it is correct."
  (interactive)
  (let* ((current-input-method (learn-alphabet-get-input-method
                                learn-alphabet-current-alphabet))
         (str (read-from-minibuffer "Symbol: " nil nil nil t nil t))
         (char (string-to-char str))
         (char-str (propertize (char-to-string char)
                               'face 'learn-alphabet-guessed-symbol)))
    (if (char-equal char learn-alphabet-current-symbol)
        (progn
          (insert char-str " is correct!\n")
          (learn-alphabet-show-symbol-name)
          (when learn-alphabet-show-help-message
            (message
             (substitute-command-keys
              "Press \\[learn-alphabet-show-new-symbol] to continue."))))
      (insert char-str " is not correct.\n")
      (when learn-alphabet-auto-guess
        (learn-alphabet-guess-current-symbol)))))

;;;###autoload
(defun learn-alphabet (alphabet &optional arg)
  "Start to learn ALPHABET.
The name of the buffer is defined by `learn-alphabet-buffer-name'.
If `learn-alphabet-use-single-buffer' is non-nil, use an existing
learn-alphabet buffer (with ARG, create a new buffer), otherwise
create a new buffer (with ARG, use an existing one)."
  (interactive
   (list (intern (completing-read "Alphabet: "
                                  (learn-alphabet-get-alphabets)))
         current-prefix-arg))
  (pop-to-buffer-same-window
   (learn-alphabet-get-buffer
    (if learn-alphabet-use-single-buffer arg (null arg))))
  (when (or (not (derived-mode-p 'learn-alphabet-mode))
            (not (eq learn-alphabet-current-alphabet alphabet)))
    (learn-alphabet-mode)
    (learn-alphabet-load-input-method alphabet)
    (setq learn-alphabet-current-alphabet alphabet)
    (learn-alphabet-show-new-symbol)))

(provide 'learn-alphabet)

;;; learn-alphabet.el ends here
