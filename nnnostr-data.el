;;; nnnostr-data.el --- Nostr data layer for nnnostr -*- lexical-binding: t; -*-

;; Copyright (C) 2026 Dilip

;; Author: Dilip | Zororg
;; Assisted-by: Claude:claude-opus-5-5
;; Keywords: news, comm
;; SPDX-License-Identifier: GPL-3.0-or-later

;; This file is not part of GNU Emacs.

;; This program is free software; you can redistribute it and/or modify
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

;; The data layer of nnnostr.  It runs nak and parses Nostr events.
;; It has no UI and does not need Gnus.  Reading needs no key.

;;; Code:

(defgroup nnnostr nil
  "Read and write Nostr in Emacs."
  :group 'comm
  :link '(url-link "https://github.com/nostr-protocol/nips"))

(defcustom nnnostr-nak-program "nak"
  "Name or full path of the nak program.
nnnostr needs nak to talk to relays and to sign events.
See https://github.com/fiatjaf/nak."
  :type 'string
  :package-version '(nnnostr . "0.1"))

(defun nnnostr-data--nak ()
  "Return the full path of nak, or signal a `user-error'."
  (or (executable-find nnnostr-nak-program)
      (user-error "The nak program `%s' is not found, and nnnostr needs it to work; install nak or set `nnnostr-nak-program'"
                  nnnostr-nak-program)))

(defun nnnostr-data--file-text (file)
  "Return the text of FILE, without surrounding whitespace."
  (with-temp-buffer
    (insert-file-contents file)
    (string-trim (buffer-string))))

(defun nnnostr-data--parse-lines ()
  "Parse each line of the current buffer as one JSON event.
Return the events as a list of alists, in buffer order."
  (goto-char (point-min))
  (skip-chars-forward " \t\r\n")
  (let (events)
    (while (not (eobp))
      (push (json-parse-buffer :object-type 'alist :array-type 'list) events)
      (skip-chars-forward " \t\r\n"))
    (nreverse events)))

(defun nnnostr-data-req (filter relays)
  "Return the events that match FILTER on RELAYS.
FILTER is a NIP-01 filter as an alist, for example
  ((kinds . [1]) (authors . [\"<hex public key>\"])).
RELAYS is a list of relay URLs.  Each event is an alist.
Signal an error when nak fails.  Reading needs no key, so nak runs
without NOSTR_SECRET_KEY.
See NIP-01: https://github.com/nostr-protocol/nips/blob/master/01.md"
  (let ((program (nnnostr-data--nak))
        (error-file (make-temp-file "nnnostr-nak-"))
        (process-environment (cons "NOSTR_SECRET_KEY" process-environment)))
    (unwind-protect
        (with-temp-buffer
          (let ((status (apply #'call-process-region (json-serialize filter) nil
                               program nil (list t error-file) nil
                               "req" relays)))
            (unless (eq status 0)
              (error "The nak req command failed with exit status %s: %s"
                     status (nnnostr-data--file-text error-file)))
            (nnnostr-data--parse-lines)))
      (delete-file error-file))))

(provide 'nnnostr-data)

;;; nnnostr-data.el ends here
