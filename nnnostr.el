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
(require 'message)
(require 'mm-decode)
(require 'gnus-art)
(require 'browse-url)
(require 'nnnostr-data)

(nnoo-declare nnnostr)

(defvoo nnnostr-directory (nnheader-concat gnus-directory "nnnostr/")
  "Directory where nnnostr keeps one file of notes per group.")

(defvoo nnnostr-relays '("wss://relay.damus.io" "wss://nos.lol")
  "Relays to read notes from.
The default is the relays that nak itself falls back to.")

(defvoo nnnostr-outbox t
  "Non-nil means use the relays that people list for themselves.
Read notes from the write relays of each author, and publish to your
write relays and to the read relays of the people you tag.  Set it to
nil for a server that must only talk to `nnnostr-relays', such as a
local test relay.  See NIP-65:
https://github.com/nostr-protocol/nips/blob/master/65.md")

(defvoo nnnostr-fetch-limit 100
  "Most notes to fetch for one group with M-g, and for a first fetch of mentions.")

(defvoo nnnostr-fetch-days 14
  "Days of notes to fetch for a new group when you update all groups with g.")

(defvoo nnnostr-npub nil
  "Your npub, or nil.
nnnostr reads your follow list (kind 3) and makes a group for each
person in it.  See NIP-02:
https://github.com/nostr-protocol/nips/blob/master/02.md")

(defvoo nnnostr-follows nil
  "More npubs to make groups for, beyond your follow list.")

(defvoo nnnostr-status-string ""
  "Last message from nnnostr.")

(nnoo-define-basics nnnostr)

(gnus-declare-backend "nnnostr" 'post 'address)

(defconst nnnostr-link-regexp
  (rx "nostr:" (or "npub" "nprofile" "note" "nevent" "naddr") "1"
      (+ (in "02-9ac-hj-np-z")))
  "Regexp for a `nostr:' link with a NIP-19 code, as NIP-21 defines it.
The last part is the bech32 alphabet.  nsec never matches.")

(defun nnnostr--server-directory ()
  "Return the directory of the group files of the current server.
Each server has its own directory, because a Gnus group belongs to
one server.  The server with an empty name uses \"default\"."
  (let ((server (nnoo-current-server 'nnnostr)))
    (file-name-as-directory
     ;; nnoo names the server "*internal-non-initialized-backend*"
     ;; before any server is opened (nnoo.el, nnoo-push-server).
     (expand-file-name (if (member server '(nil "" "*internal-non-initialized-backend*"))
                           "default"
                         server)
                       nnnostr-directory))))

(defun nnnostr--store-file (group)
  "Return the file that stores the notes of GROUP."
  (expand-file-name (concat group ".jsonl") (nnnostr--server-directory)))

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

(defun nnnostr--groups ()
  "Return the names of the groups of the current server, one per file."
  (let ((directory (nnnostr--server-directory)))
    (when (file-directory-p directory)
      (mapcar #'file-name-base
              (directory-files directory nil (rx ".jsonl" string-end))))))

(defun nnnostr--pubkey (group)
  "Return the public key in hex that GROUP, an npub, names."
  (let ((pubkey (nnnostr-data-decode group)))
    (unless (nnnostr-data-hex-id-p pubkey)
      (error "The group name %s is not an npub" group))
    pubkey))

(defvar nnnostr--names (make-hash-table :test #'equal)
  "Profile names by public key in hex, for this Emacs session.")

(defvar nnnostr--nevents (make-hash-table :test #'equal)
  "Nevent codes by event id, for this Emacs session.")

(defun nnnostr--cache-nevents (events)
  "Encode EVENTS and their parents that have no nevent yet, in one nak call."
  (let (pointers)
    (dolist (event events)
      (push (cons (alist-get 'id event) (alist-get 'pubkey event)) pointers)
      (when-let* ((parent (car (last (nnnostr-data-thread-ids event)))))
        (push (cons parent nil) pointers)))
    (setq pointers (seq-uniq (seq-remove (lambda (pointer) (gethash (car pointer) nnnostr--nevents))
                                         (nreverse pointers))
                             (lambda (pointer other) (equal (car pointer) (car other)))))
    (seq-mapn (lambda (pointer code) (puthash (car pointer) code nnnostr--nevents))
              pointers
              (nnnostr-data-nevents pointers (car nnnostr-relays)))))

(defconst nnnostr-mentions-group "mentions"
  "The group with notes from other people that tag `nnnostr-npub'.")

(defun nnnostr--notes-by (group)
  "Return the latest kind 1 notes of the person that GROUP, an npub, names."
  (let ((pubkey (nnnostr--pubkey group)))
    (nnnostr--by-author
     (nnnostr-data-req (list (cons 'kinds [1])
                             (cons 'authors (vector pubkey))
                             (cons 'limit nnnostr-fetch-limit))
                       nnnostr-relays nnnostr-outbox)
     1 pubkey)))

(defun nnnostr--mention-p (event pubkey)
  "Return non-nil if EVENT is a note by someone else that tags PUBKEY.
A relay may send notes that do not match the filter, so check here."
  (and (equal (alist-get 'kind event) 1)
       (not (equal (alist-get 'pubkey event) pubkey))
       (member pubkey (nnnostr-data-follows event))))

(defun nnnostr--mentions-filter (pubkey since)
  "Return the filter for notes that tag PUBKEY, newer than SINCE or the last few."
  (append (list (cons 'kinds [1]) (cons '\#p (vector pubkey)))
          (if since (list (cons 'since since)) (list (cons 'limit nnnostr-fetch-limit)))))

(defun nnnostr--mentions ()
  "Return the latest kind 1 notes from other people that tag `nnnostr-npub'.
With `nnnostr-outbox', read them from your read relays (NIP-65)."
  (unless nnnostr-npub
    (user-error "Set nnnostr-npub in the server to read mentions"))
  (let ((pubkey (nnnostr--pubkey nnnostr-npub)))
    (seq-filter (lambda (event) (nnnostr--mention-p event pubkey))
                (nnnostr-data-req (nnnostr--mentions-filter pubkey nil)
                                  nnnostr-relays nnnostr-outbox))))

(defun nnnostr--fetch (group)
  "Fetch the latest notes of GROUP and store the new ones.
GROUP is an npub, or `nnnostr-mentions-group'.  Also fetch the names of
the authors that this session does not know.
Return all stored notes as a list of (NUMBER . EVENT)."
  (unless (file-exists-p (nnnostr--store-file group))
    (error "No file for group %s in %s; make the group again with G m"
           group (nnnostr--server-directory)))
  (let ((entries (nnnostr--store-add group (if (equal group nnnostr-mentions-group)
                                               (nnnostr--mentions)
                                             (nnnostr--notes-by group)))))
    (nnnostr--fetch-names (mapcar (lambda (entry) (alist-get 'pubkey (cdr entry))) entries))
    entries))

(defun nnnostr--fetch-names (pubkeys)
  "Fetch the profiles of the PUBKEYS that have no name yet, in one call.
See NIP-01 and NIP-24: https://github.com/nostr-protocol/nips/blob/master/24.md"
  (when-let* ((new (seq-uniq (seq-remove (lambda (pubkey) (gethash pubkey nnnostr--names))
                                         pubkeys))))
    (let ((profiles (nnnostr-data-req (list (cons 'kinds [0]) (cons 'authors (vconcat new)))
                                      nnnostr-relays nnnostr-outbox)))
      (dolist (pubkey new)
        (when-let* ((own (nnnostr--by-author profiles 0 pubkey))
                    (name (nnnostr-data-profile-name (nnnostr-data-latest own))))
          (puthash pubkey name nnnostr--names))))))

(defun nnnostr--by-author (events kind pubkey)
  "Return the EVENTS of KIND by PUBKEY.
A relay may send events that do not match the filter, and nak only
checks signatures, so check the author and kind here."
  (seq-filter (lambda (event)
                (and (equal (alist-get 'kind event) kind)
                     (equal (alist-get 'pubkey event) pubkey)))
              events))

(defun nnnostr--message-id (id)
  "Return the Message-ID for the event ID."
  (format "<%s@nostr>" id))

(defun nnnostr--subject (content)
  "Return the first line of CONTENT as a subject, without tabs."
  (let ((line (car (split-string (string-trim content) "\n"))))
    (truncate-string-to-width (string-replace "\t" " " (or line "")) 80)))

(defvar nnnostr--npubs (make-hash-table :test #'equal)
  "Npubs by public key in hex, for this Emacs session.")

(defun nnnostr--cache-npubs (events)
  "Encode the authors of EVENTS that have no npub yet, in one nak call."
  (let ((new (seq-uniq (seq-remove (lambda (pubkey) (gethash pubkey nnnostr--npubs))
                                   (mapcar (lambda (event) (alist-get 'pubkey event)) events)))))
    (seq-mapn (lambda (pubkey npub) (puthash pubkey npub nnnostr--npubs))
              new (nnnostr-data-npubs new))))

(defun nnnostr--cache-codes (events)
  "Encode the npubs and nevents that EVENTS need, with one nak call each."
  (nnnostr--cache-npubs events)
  (nnnostr--cache-nevents events))

(defun nnnostr--npub (event)
  "Return the npub of the author of EVENT, or the hex key if it is not known."
  (let ((pubkey (alist-get 'pubkey event)))
    (gethash pubkey nnnostr--npubs pubkey)))

(defun nnnostr--from (event)
  "Return the From header of EVENT: the author's profile name and npub."
  (if-let* ((name (gethash (alist-get 'pubkey event) nnnostr--names)))
      (message-make-from name (concat (nnnostr--npub event) "@nostr"))
    (nnnostr--npub event)))

(defun nnnostr--header (number event)
  "Return the Gnus header of EVENT, article NUMBER."
  (make-full-mail-header
   number
   (nnnostr--subject (alist-get 'content event))
   (nnnostr--from event)
   (message-make-date (alist-get 'created_at event))
   (nnnostr--message-id (alist-get 'id event))
   (mapconcat #'nnnostr--message-id (nnnostr-data-thread-ids event) " ")
   0 0))

(defun nnnostr--find-entry (article entries)
  "Return the entry of ARTICLE in ENTRIES.
ARTICLE is an article number or a Message-ID string."
  (if (numberp article)
      (assq article entries)
    (seq-find (lambda (entry)
                (equal (nnnostr--message-id (alist-get 'id (cdr entry))) article))
              entries)))

(defun nnnostr--links (content)
  "Return the `nostr:' links in CONTENT, each once, in order."
  (let ((start 0)
        links)
    (while (string-match nnnostr-link-regexp content start)
      (push (match-string 0 content) links)
      (setq start (match-end 0)))
    (delete-dups (nreverse links))))

(defun nnnostr--link-headers (event nevent)
  "Return header lines with the links of EVENT.
NEVENT is the nevent code of EVENT.  Archived-At is the RFC 5064 header
for the place where a message is archived."
  (let ((parent (car (last (nnnostr-data-thread-ids event)))))
    (concat (format "Archived-At: <%s>\n" (nnnostr-data-web-url nevent 1))
            (format "X-Nostr-Event: nostr:%s\n" nevent)
            (format "X-Nostr-Author: %s\n" (nnnostr-data-web-url (nnnostr--npub event)))
            (when parent
              (format "X-Nostr-Reply-To: %s\n"
                      (nnnostr-data-web-url (gethash parent nnnostr--nevents) 1)))
            (mapconcat (lambda (link) (format "X-Nostr-Link: %s\n" (nnnostr-data-web-url link)))
                       (nnnostr--links (alist-get 'content event))
                       ""))))

(defun nnnostr--insert-article (group number event)
  "Insert EVENT, article NUMBER in GROUP, as a plain text article.
The headers hold all links.  The body ends with the web page of the
note, because `gnus-summary-browse-url' reads links from the body only."
  (nnnostr--cache-codes (list event))
  (let* ((header (nnnostr--header number event))
         (hashtags (nnnostr-data-hashtags event))
         (nevent (gethash (alist-get 'id event) nnnostr--nevents)))
    (insert "From: " (mail-header-from header) "\n"
            "Newsgroups: " group "\n"
            "Subject: " (mail-header-subject header) "\n"
            "Date: " (mail-header-date header) "\n"
            "Message-ID: " (mail-header-id header) "\n")
    (unless (string-empty-p (mail-header-references header))
      (insert "References: " (mail-header-references header) "\n"))
    (when hashtags
      (insert "Keywords: " (string-join hashtags ", ") "\n"))
    (insert (nnnostr--link-headers event nevent))
    ;; Same as nnrss.el: the body is already decoded text.
    (insert "Content-Type: text/plain; charset=gnus-decoded\n\n"
            (alist-get 'content event)
            "\n\nLink: " (nnnostr-data-web-url nevent 1) "\n")))

(defun nnnostr--change-server (server)
  "Make SERVER the current nnnostr server, and open it if needed."
  (when (and server (not (nnnostr-server-opened server)))
    (nnnostr-open-server server)))

(defun nnnostr--report (text)
  "Show TEXT as an nnnostr error and keep it as the status.  Return nil."
  (nnheader-message 1 "nnnostr: %s" text)
  (nnheader-report 'nnnostr "%s" text))

(deffoo nnnostr-request-create-group (group &optional server _args)
  "Create GROUP on SERVER: check that it is an npub, and make its file.
The mentions group needs no check."
  (nnnostr--change-server server)
  (condition-case err
      (progn
        (unless (equal group nnnostr-mentions-group)
          (nnnostr--pubkey group))
        (nnnostr--make-group-file group)
        t)
    (error (nnheader-report 'nnnostr "%s" (error-message-string err)))))

(defun nnnostr--make-group-file (group)
  "Make the empty file of GROUP, unless it exists."
  (let ((file (nnnostr--store-file group)))
    (make-directory (file-name-directory file) t)
    (unless (file-exists-p file)
      (write-region "" nil file nil 'silent))))

(defun nnnostr--fetch-follows (pubkey)
  "Return the npubs in the newest follow list of PUBKEY, from the relays."
  (let ((lists (nnnostr--by-author
                (nnnostr-data-req (list (cons 'kinds [3]) (cons 'authors (vector pubkey)))
                                  nnnostr-relays nnnostr-outbox)
                3 pubkey)))
    (and lists (nnnostr-data-npubs (nnnostr-data-follows (nnnostr-data-latest lists))))))

(defun nnnostr--followed-npubs ()
  "Return the npubs to make groups for: your follow list, then `nnnostr-follows'.
Check each npub in `nnnostr-follows', since it comes from user input."
  (mapc #'nnnostr--pubkey nnnostr-follows)
  (delete-dups (append (and nnnostr-npub (nnnostr--fetch-follows (nnnostr--pubkey nnnostr-npub)))
                       (copy-sequence nnnostr-follows))))

(deffoo nnnostr-request-newgroups (_date &optional server)
  "Make a group for each person you follow, then list all groups on SERVER.
With `nnnostr-npub', also make the mentions group.
Gnus keeps only the groups it does not know yet, as for nnml, which
also answers with its whole list."
  (nnnostr--change-server server)
  (condition-case err
      (mapc #'nnnostr--make-group-file
            (append (and nnnostr-npub (list nnnostr-mentions-group))
                    (nnnostr--followed-npubs)))
    (error (nnnostr--report (error-message-string err))))
  (nnnostr-request-list server))

(defun nnnostr--newest (entries)
  "Return the time of the newest note in ENTRIES, or nil if there is none."
  (and entries (seq-max (mapcar (lambda (entry) (alist-get 'created_at (cdr entry))) entries))))

(defun nnnostr--scan-filters (people mentions-since me)
  "Return the filters that fetch new notes for PEOPLE and mentions, in one run.
PEOPLE is a list of (PUBKEY . NEWEST), where NEWEST is the time of the
newest stored note, or nil for a new group.  Each filter covers many
people, since nak sends filter lines one after another.
- People with notes share one filter, since the newest stored note of
  all of them, less an hour for notes that reach relays late.
- New people share one filter for the last `nnnostr-fetch-days' days.
- With ME, add the mentions filter, since MENTIONS-SINCE."
  (let ((stored (seq-filter #'cdr people))
        (new (seq-remove #'cdr people)))
    (append (and stored
                 (list (list (cons 'kinds [1])
                             (cons 'authors (vconcat (mapcar #'car stored)))
                             (cons 'since (- (seq-max (mapcar #'cdr stored)) 3600)))))
            (and new
                 (list (list (cons 'kinds [1])
                             (cons 'authors (vconcat (mapcar #'car new)))
                             (cons 'since (- (truncate (float-time))
                                             (* nnnostr-fetch-days 86400))))))
            (and me (list (nnnostr--mentions-filter me mentions-since))))))

(defun nnnostr--scan-all ()
  "Fetch new notes for every group of the current server in one nak run.
Decode all group npubs in one call, ask the relays once, and sort the
notes into the groups.  Then fetch all new names in one call."
  (let* ((groups (remove nnnostr-mentions-group (nnnostr--groups)))
         (me-npub (and nnnostr-npub
                       (file-exists-p (nnnostr--store-file nnnostr-mentions-group))
                       nnnostr-npub))
         (pubkeys (nnnostr-data-pubkeys (append groups (and me-npub (list me-npub)))))
         (me (and me-npub (car (last pubkeys))))
         (people (seq-mapn (lambda (group pubkey)
                             (cons group (cons pubkey (nnnostr--newest (nnnostr--store-read group)))))
                           groups pubkeys))
         (events (nnnostr-data-req-filters
                  (nnnostr--scan-filters
                   (mapcar #'cdr people)
                   (and me (nnnostr--newest (nnnostr--store-read nnnostr-mentions-group)))
                   me)
                  nnnostr-relays nnnostr-outbox))
         (fetched-authors nil))
    (dolist (person people)
      (let ((own (nnnostr--by-author events 1 (nth 1 person))))
        (nnnostr--store-add (car person) own)
        (setq fetched-authors (append (mapcar (lambda (event) (alist-get 'pubkey event)) own) fetched-authors))))
    (when me
      (let ((mentions (seq-filter (lambda (event) (nnnostr--mention-p event me)) events)))
        (nnnostr--store-add nnnostr-mentions-group mentions)
        (setq fetched-authors (append (mapcar (lambda (event) (alist-get 'pubkey event)) mentions) fetched-authors))))
    (nnnostr--fetch-names fetched-authors)))

(deffoo nnnostr-request-scan (&optional group server)
  "Fetch new notes for GROUP on SERVER, or for all groups if GROUP is nil.
All groups share one nak run, so the time does not grow with the
number of groups.  Show an error when the fetch fails."
  (nnnostr--change-server server)
  (condition-case err
      (if group
          (nnnostr--fetch group)
        (nnnostr--scan-all))
    (error (nnnostr--report (format "%s: %s" (or group "all groups")
                                    (error-message-string err)))))
  t)

(deffoo nnnostr-request-list (&optional server)
  "Insert one active line per group on SERVER, from the local files only."
  (nnnostr--change-server server)
  (with-current-buffer nntp-server-buffer
    (erase-buffer)
    (dolist (group (nnnostr--groups))
      (let ((count (length (nnnostr--store-read group))))
        (insert (format "%S %d 1 y\n" group count)))))
  t)

(deffoo nnnostr-request-group (group &optional server dont-check _info)
  "Report the article range of GROUP on SERVER, from its local file.
With DONT-CHECK, do nothing.  `nnnostr-request-scan' fetches new notes."
  (nnnostr--change-server server)
  (if dont-check
      t
    (condition-case err
        (let ((count (length (nnnostr--store-read group))))
          (nnheader-insert "211 %d 1 %d %S\n" count count group)
          t)
      (error (nnheader-report 'nnnostr "%s" (error-message-string err))))))

(deffoo nnnostr-retrieve-headers (articles &optional group server _fetch-old)
  "Insert NOV lines for ARTICLES of GROUP on SERVER."
  (nnnostr--change-server server)
  (let* ((entries (nnnostr--store-read group))
         (wanted (delq nil (mapcar (lambda (article) (nnnostr--find-entry article entries))
                                   articles))))
    ;; Encode the codes of the whole summary at once, so that opening an
    ;; article needs no nak call.  Without them From shows the hex key,
    ;; so only report a failure.
    (condition-case err
        (nnnostr--cache-codes (mapcar #'cdr wanted))
      (error (nnnostr--report (error-message-string err))))
    (with-current-buffer nntp-server-buffer
      (erase-buffer)
      (dolist (entry wanted)
        (nnheader-insert-nov (nnnostr--header (car entry) (cdr entry))))))
  'nov)

(deffoo nnnostr-request-article (article &optional group server to-buffer)
  "Insert ARTICLE of GROUP on SERVER in TO-BUFFER.
ARTICLE is an article number or a Message-ID.  Return (GROUP . NUMBER)."
  (nnnostr--change-server server)
  (condition-case err
      (if-let* ((entry (nnnostr--find-entry article (nnnostr--store-read group))))
          (with-current-buffer (or to-buffer nntp-server-buffer)
            (erase-buffer)
            (nnnostr--insert-article group (car entry) (cdr entry))
            (cons group (car entry)))
        (nnheader-report 'nnnostr "No article %s in %s" article group))
    (error (nnheader-report 'nnnostr "%s" (error-message-string err)))))

(defun nnnostr--draft-field (header)
  "Return the value of HEADER in the draft in the current buffer, or nil."
  (save-restriction
    (message-narrow-to-head)
    (message-fetch-field header)))

(defun nnnostr--draft-body ()
  "Return the plain text body of the encoded draft in the current buffer."
  (let ((handle (mm-dissect-buffer t t)))
    (unwind-protect
        (string-trim
         (decode-coding-string
          (mm-get-part handle)
          (intern (or (mail-content-type-get (mm-handle-type handle) 'charset) "utf-8"))))
      (mm-destroy-parts handle))))

(defun nnnostr--draft-parent (group)
  "Return the event that the draft in the current buffer replies to, or nil.
The last Message-ID in References is the parent.  Find it in GROUP."
  (when-let* ((references (nnnostr--draft-field "References")))
    (let ((parent (car (last (split-string references)))))
      (or (cdr (nnnostr--find-entry parent (nnnostr--store-read group)))
          (user-error "The note %s is not in group %s" parent group)))))

(defun nnnostr--confirm-publish (event &optional summary)
  "Show EVENT and the relays it goes to, and ask whether to publish it.
SUMMARY, if given, is a line shown above the event."
  (with-current-buffer-window "*nnnostr publish*" nil
      (lambda (window answer)
        (quit-window t window)
        answer)
    (insert (if summary (concat summary "\n\n") "")
            (format "Publish this event to %s%s?\n\n" (string-join nnnostr-relays " ")
                    (if nnnostr-outbox ", your write relays and the read relays of tagged people" ""))
            (nnnostr-data-event-json event) "\n")
    (yes-or-no-p (format "Publish to %d relays? " (length nnnostr-relays)))))

(defun nnnostr--publish (event &optional summary)
  "Show EVENT and SUMMARY, ask, then sign and publish EVENT.
Sign with the key of `nnnostr-npub'.  Return the signed event, or nil
when the answer is no."
  (unless nnnostr-npub
    (user-error "Set nnnostr-npub in the server to publish"))
  (when (nnnostr--confirm-publish event summary)
    (nnnostr-data-publish event nnnostr-npub nnnostr-relays nnnostr-outbox)))

(deffoo nnnostr-request-post (&optional server)
  "Publish the draft in the current buffer as a note on SERVER.
A draft with References replies to the last note in it.  Ask first,
and sign with the key of `nnnostr-npub'.  Return t when published."
  (nnnostr--change-server server)
  (condition-case err
      (let* ((group (nnnostr--draft-field "Newsgroups"))
             (note (nnnostr-data-note (nnnostr--draft-body)
                                      (and group (nnnostr--draft-parent group))
                                      (car nnnostr-relays))))
        (if (nnnostr--publish note)
            t
          (nnheader-report 'nnnostr "Not published")))
    (error (nnnostr--report (error-message-string err)))))

(defun nnnostr--summary-event ()
  "Return the note at point in an nnnostr summary buffer.
Make its server the current one, so that its server variables apply."
  (let ((method (and (derived-mode-p 'gnus-summary-mode)
                     (gnus-find-method-for-group gnus-newsgroup-name))))
    (unless (eq (car method) 'nnnostr)
      (user-error "Use this in the summary buffer of an nnnostr group"))
    (gnus-check-server method)
    (nnnostr--change-server (nth 1 method))
    (let ((id (mail-header-id (gnus-summary-article-header)))
          (group (gnus-group-real-name gnus-newsgroup-name)))
      (or (cdr (nnnostr--find-entry id (nnnostr--store-read group)))
          (user-error "No note %s in %s" id group)))))

(defun nnnostr-react (content)
  "React to the note at point with CONTENT.  \"+\" is a like.
With a prefix argument, ask for CONTENT, such as an emoji.
See NIP-25: https://github.com/nostr-protocol/nips/blob/master/25.md"
  (interactive (list (if current-prefix-arg (read-string "Reaction: ") "+")))
  (let ((event (nnnostr--summary-event)))
    (when (nnnostr--publish (nnnostr-data-reaction event content (or (car nnnostr-relays) "")))
      (message "Reacted with %s" content))))

(defun nnnostr--change-follow (follow)
  "Follow the author of the note at point when FOLLOW is non-nil, else unfollow.
A new follow list replaces the old one, so start from the newest list
on the relays, show how the count changes, and ask."
  (let* ((author (alist-get 'pubkey (nnnostr--summary-event)))
         (me (nnnostr--pubkey (or nnnostr-npub (user-error "Set nnnostr-npub in the server"))))
         (lists (nnnostr--by-author
                 (nnnostr-data-req (list (cons 'kinds [3]) (cons 'authors (vector me)))
                                   nnnostr-relays nnnostr-outbox)
                 3 me))
         (current (and lists (nnnostr-data-latest lists))))
    (unless (or current
                (yes-or-no-p "No follow list found; start a new one, replacing any list these relays missed? "))
      (user-error "Follow list not changed"))
    (let ((new (nnnostr-data-follow-list current author follow)))
      (when (nnnostr--publish new (format "Your follow list goes from %d to %d people."
                                          (length (nnnostr-data-follows current))
                                          (length (nnnostr-data-follows new))))
        (message "Done.  Press F in the group buffer to update the groups")))))

(defun nnnostr-follow ()
  "Follow the author of the note at point.
See NIP-02: https://github.com/nostr-protocol/nips/blob/master/02.md"
  (interactive)
  (nnnostr--change-follow t))

(defun nnnostr-unfollow ()
  "Stop following the author of the note at point.
See NIP-02: https://github.com/nostr-protocol/nips/blob/master/02.md"
  (interactive)
  (nnnostr--change-follow nil))

(deffoo nnnostr-close-group (_group &optional _server)
  "Close the group.  nnnostr keeps no state for an open group."
  t)

(defun nnnostr-browse-url (url &rest _arguments)
  "Open the `nostr:' URL in a web page from `nnnostr-web-urls'."
  (browse-url (nnnostr-data-web-url url)))

;; browse-url.el asks packages to add their handlers here.
(add-to-list 'browse-url-default-handlers (cons "\\`nostr:" #'nnnostr-browse-url))

(add-to-list 'gnus-button-alist
             (list nnnostr-link-regexp 0 '(>= gnus-button-browse-level 0) #'browse-url 0)
             t)

(provide 'nnnostr)

;;; nnnostr.el ends here
