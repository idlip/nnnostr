;;; nnnostr.el --- Gnus back end for Nostr -*- lexical-binding: t; -*-

;; Copyright (C) 2026 Dilip

;; Author: Dilip | Zororg
;; Assisted-by: Claude:claude-opus-5-5
;; Version: 0.1.0
;; Package-Requires: ((emacs "30.1"))
;; Keywords: news, comm
;; URL: https://github.com/idlip/nnnostr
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

;; Read Nostr notes in Gnus.  One group shows the notes of one person.
;; nnnostr keeps the notes of each group in one local file, so article
;; numbers stay the same between sessions.

;;; Code:

(require 'gnus)
(require 'nnoo)
(require 'nnheader)
(require 'nnnostr-data)

(nnoo-declare nnnostr)

(defvoo nnnostr-directory (nnheader-concat gnus-directory "nnnostr/")
  "Directory where nnnostr keeps one file of notes per group.")

(defun nnnostr--store-file (group)
  "Return the file that stores the notes of GROUP."
  (expand-file-name (concat group ".jsonl") nnnostr-directory))

(defun nnnostr--store-read (group)
  "Return the stored notes of GROUP as a list of (NUMBER . EVENT).
The article number of a note is its line number in the file."
  (let ((file (nnnostr--store-file group))
        (coding-system-for-read 'utf-8-unix))
    (when (file-exists-p file)
      (with-temp-buffer
        (insert-file-contents file)
        (seq-map-indexed (lambda (event index) (cons (1+ index) event))
                         (nnnostr-data-parse-lines))))))

(defun nnnostr--event-older-p (event other)
  "Return non-nil if EVENT sorts before OTHER: by time, then by id."
  (let ((time (alist-get 'created_at event))
        (other-time (alist-get 'created_at other)))
    (or (< time other-time)
        (and (= time other-time)
             (string< (alist-get 'id event) (alist-get 'id other))))))

(defun nnnostr--new-events (events entries)
  "Return the EVENTS that are not in ENTRIES, each once, oldest first."
  (let ((known (make-hash-table :test #'equal))
        new)
    (dolist (entry entries)
      (puthash (alist-get 'id (cdr entry)) t known))
    (dolist (event events)
      (unless (gethash (alist-get 'id event) known)
        (puthash (alist-get 'id event) t known)
        (push event new)))
    (sort new #'nnnostr--event-older-p)))

(defun nnnostr--store-append (group events)
  "Append EVENTS to the file of GROUP, one JSON line each."
  (let ((file (nnnostr--store-file group))
        (coding-system-for-write 'utf-8-unix))
    (make-directory (file-name-directory file) t)
    (with-temp-buffer
      (dolist (event events)
        (insert (nnnostr-data-event-json event) "\n"))
      (write-region nil nil file t 'silent))))

(defun nnnostr--store-add (group events)
  "Store the new notes among EVENTS for GROUP.
Each new note gets the next article number.  Known notes keep theirs.
Return all stored notes as a list of (NUMBER . EVENT)."
  (let* ((entries (nnnostr--store-read group))
         (count (length entries))
         (new (nnnostr--new-events events entries)))
    (when new
      (nnnostr--store-append group new))
    (append entries
            (seq-map-indexed (lambda (event index) (cons (+ count index 1) event))
                             new))))

(provide 'nnnostr)

;;; nnnostr.el ends here
