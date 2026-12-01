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

(require 'subr-x)
(require 'auth-source)

(defgroup nnnostr nil
  "Read and write Nostr in Emacs."
  :group 'comm
  :link '(url-link "https://github.com/nostr-protocol/nips"))

(defcustom nnnostr-nak-program "nak"
  "Name or full path of the nak program.
nnnostr needs nak to talk to relays and to sign events.
See https://github.com/fiatjaf/nak."
  :type 'string
  :group 'nnnostr
  :package-version '(nnnostr . "0.1"))

(defcustom nnnostr-web-urls '((t . "https://njump.me/%s"))
  "Web pages that open `nostr:' links, by event kind.
Each element is (KIND . TEMPLATE).  KIND is an event kind number, or t
for every other link.  In TEMPLATE, %s is the NIP-19 code of the link.
Only naddr codes, and some nevent codes, carry a kind.
See NIP-21: https://github.com/nostr-protocol/nips/blob/master/21.md"
  :type '(alist :key-type (choice (integer :tag "Kind") (const :tag "Any other" t))
                :value-type (string :tag "URL template"))
  :group 'nnnostr
  :package-version '(nnnostr . "0.1"))

(defcustom nnnostr-nak-timeout 60
  "Seconds to wait for one nak command before it is stopped.
Reads end in about a second.  Signing with a bunker may need time
while you approve the note on another device."
  :type 'natnum
  :group 'nnnostr
  :package-version '(nnnostr . "0.1"))

(defun nnnostr-data--program ()
  "Return the full path of nak, or signal a `user-error'."
  (or (executable-find nnnostr-nak-program)
      (user-error "The nak program `%s' is not found, and nnnostr needs it to work; install nak or set `nnnostr-nak-program'"
                  nnnostr-nak-program)))

(defun nnnostr-data-parse-lines ()
  "Parse each line of the current buffer as one JSON event.
Return the events as a list of alists, in buffer order."
  (goto-char (point-min))
  (skip-chars-forward " \t\r\n")
  (let (events)
    (while (not (eobp))
      (push (json-parse-buffer :object-type 'alist :array-type 'list) events)
      (skip-chars-forward " \t\r\n"))
    (nreverse events)))

(defun nnnostr-data--wait (process stderr seconds)
  "Wait until PROCESS and its STDERR pipe end, for at most SECONDS.
Stop PROCESS and signal an error when the time runs out."
  (let ((deadline (+ (float-time) seconds)))
    (while (and (or (process-live-p process) (process-live-p stderr))
                (< (float-time) deadline))
      (accept-process-output nil 0.05))
    (when (process-live-p process)
      (delete-process process)
      (error "The nak command took more than %s seconds and was stopped" seconds))))

(defun nnnostr-data--run-nak (input arguments &optional secret)
  "Run nak with ARGUMENTS and the string INPUT on stdin, and return its stdout.
SECRET, a key or bunker URL, goes to nak only as NOSTR_SECRET_KEY.
Without SECRET, nak runs with no key at all.  Stop nak after
`nnnostr-nak-timeout' seconds.  When nak fails, signal an error with
its own message, with SECRET replaced by [secret]."
  (let* ((output (generate-new-buffer " *nnnostr-nak-output*"))
         (errors (generate-new-buffer " *nnnostr-nak-errors*"))
         (stderr (make-pipe-process :name "nnnostr-nak-errors" :buffer errors
                                    :noquery t :sentinel #'ignore))
         (process-environment (cons (if secret
                                        (concat "NOSTR_SECRET_KEY=" secret)
                                      "NOSTR_SECRET_KEY")
                                    process-environment))
         (process (make-process :name "nnnostr-nak" :buffer output :stderr stderr
                                :command (cons (nnnostr-data--program) arguments)
                                :connection-type 'pipe :coding 'utf-8-unix
                                :noquery t :sentinel #'ignore)))
    (unwind-protect
        (progn
          (process-send-string process input)
          (process-send-eof process)
          (nnnostr-data--wait process stderr nnnostr-nak-timeout)
          (unless (eq (process-exit-status process) 0)
            (let ((message (with-current-buffer errors (string-trim (buffer-string)))))
              (error "The nak %s command failed with exit status %s: %s"
                     (car arguments) (process-exit-status process)
                     (if secret (string-replace secret "[secret]" message) message))))
          (with-current-buffer output (buffer-string)))
      (delete-process process)
      (delete-process stderr)
      (kill-buffer output)
      (kill-buffer errors))))

(defun nnnostr-data-req-filters (filters relays &optional outbox)
  "Return the events that match any of FILTERS on RELAYS, in one nak run.
nak reads one filter per line and sends each to the relays, over the
same connections.  With OUTBOX, also read from the write relays of
each author (NIP-65).  Each filter is a NIP-01 filter as an alist, for
example ((kinds . [1]) (authors . [\"<hex public key>\"])).  RELAYS is
a list of relay URLs.  Each event is an alist.  Signal an error when
nak fails.  Reading needs no key.
See NIP-01: https://github.com/nostr-protocol/nips/blob/master/01.md"
  (with-temp-buffer
    (insert (nnnostr-data--run-nak (mapconcat (lambda (filter) (concat (json-serialize filter) "\n"))
                                              filters "")
                                   (append (list "req") (and outbox (list "--outbox")) relays)))
    (nnnostr-data-parse-lines)))

(defun nnnostr-data-req (filter relays &optional outbox)
  "Return the events that match FILTER on RELAYS.
See `nnnostr-data-req-filters' for FILTER, RELAYS and OUTBOX."
  (nnnostr-data-req-filters (list filter) relays outbox))

(defun nnnostr-data-decode (code)
  "Return the value that the NIP-19 CODE holds, as nak decode prints it.
For an npub, this is the public key in hex.
See NIP-19: https://github.com/nostr-protocol/nips/blob/master/19.md"
  (string-trim (nnnostr-data--run-nak "" (list "decode" code))))

(defun nnnostr-data--code-kind (code)
  "Return the event kind that the NIP-19 CODE holds, or nil.
nak decode prints a JSON object for codes with extra data, and plain
hex for npub and note."
  (let ((decoded (nnnostr-data-decode code)))
    (when (string-prefix-p "{" decoded)
      (alist-get 'kind (json-parse-string decoded :object-type 'alist)))))

(defun nnnostr-data-web-url (link &optional kind)
  "Return the web page for the `nostr:' LINK, from `nnnostr-web-urls'.
KIND is the event kind when the caller knows it.  Otherwise read it
from the code; only naddr and nevent codes can hold one.
Refuse nsec links: NIP-21 forbids them, and they hold a secret key."
  (let ((code (string-remove-prefix "nostr:" link)))
    (when (string-prefix-p "nsec" code)
      (user-error "Refusing to open a link that holds a secret key (nsec)"))
    (let* ((kind (or kind
                     (and (string-match-p (rx string-start (or "naddr1" "nevent1")) code)
                          (nnnostr-data--code-kind code))))
           (template (or (alist-get kind nnnostr-web-urls)
                         (alist-get t nnnostr-web-urls))))
      (format template code))))

(defun nnnostr-data--pointer-json (pointer relay)
  "Return POINTER, (ID . AUTHOR), with RELAY as one line of JSON for nak encode."
  (json-serialize (append (list (cons 'id (car pointer)))
                          (and (cdr pointer) (list (cons 'author (cdr pointer))))
                          (and relay (list (cons 'relays (vector relay)))))))

(defun nnnostr-data-nevents (pointers relay)
  "Return the nevent codes of POINTERS, in order, from one nak call.
Each pointer is (ID . AUTHOR), where AUTHOR is a public key in hex or
nil.  RELAY, if not nil, is a hint in every code.
See NIP-19: https://github.com/nostr-protocol/nips/blob/master/19.md"
  (when pointers
    (let ((codes (split-string
                  (nnnostr-data--run-nak
                   (mapconcat (lambda (pointer)
                                (concat (nnnostr-data--pointer-json pointer relay) "\n"))
                              pointers "")
                   (list "encode"))
                  "\n" t)))
      (unless (= (length codes) (length pointers))
        (error "The nak encode command returned %d codes for %d events"
               (length codes) (length pointers)))
      codes)))

(defun nnnostr-data-follows (event)
  "Return the public keys in hex in the \"p\" tags of EVENT, each once.
For a kind 3 follow list, these are the people followed.  Drop \"p\"
tags that do not hold a valid key.
See NIP-02: https://github.com/nostr-protocol/nips/blob/master/02.md"
  (delete-dups
   (seq-filter #'nnnostr-data-hex-id-p
               (mapcar (lambda (tag) (and (equal (car tag) "p") (nth 1 tag)))
                       (alist-get 'tags event)))))

(defun nnnostr-data-pubkeys (npubs)
  "Return the public key in hex of each of NPUBS, in order.
Use one nak call, which reads the npubs on stdin.  Signal an error if
an npub does not hold a valid key."
  (when npubs
    (let ((pubkeys (split-string (nnnostr-data--run-nak (concat (string-join npubs "\n") "\n")
                                                        (list "decode"))
                                 "\n" t)))
      (unless (and (= (length pubkeys) (length npubs))
                   (seq-every-p #'nnnostr-data-hex-id-p pubkeys))
        (error "The nak decode command did not return one key per npub"))
      pubkeys)))

(defun nnnostr-data-npubs (pubkeys)
  "Return the npub of each of PUBKEYS, in hex, in order.
Use one nak call, which reads the keys on stdin."
  (when pubkeys
    (split-string (nnnostr-data--run-nak (concat (string-join pubkeys "\n") "\n")
                                         (list "encode" "npub"))
                  "\n" t)))

(defun nnnostr-data-reply-tags (parent relay)
  "Return the NIP-10 tags of a reply to the event PARENT.
Mark the thread root and PARENT, and tag the author of PARENT and the
people PARENT tags.  RELAY is the relay hint, or \"\".
See NIP-10: https://github.com/nostr-protocol/nips/blob/master/10.md"
  (let ((id (alist-get 'id parent))
        (author (alist-get 'pubkey parent))
        (root (car (nnnostr-data-thread-ids parent))))
    (append (if root
                (list (list "e" root relay "root")
                      (list "e" id relay "reply" author))
              (list (list "e" id relay "root" author)))
            (mapcar (lambda (pubkey) (list "p" pubkey))
                    (delete-dups (cons author (nnnostr-data-follows parent)))))))

(defun nnnostr-data--check-secret (secret)
  "Signal a `user-error' unless SECRET is a key form nak can use here.
Accept a hex key of 64 characters, an nsec, or a bunker URL.  nak
pads a short hex key and would sign with the wrong key, and asks for
the password of an ncryptsec on a terminal only.  Never show SECRET."
  (cond ((or (null secret) (string-empty-p secret))
         (user-error "No Nostr key in auth-source; add \"machine nostr login NPUB password NSEC\""))
        ((string-prefix-p "ncryptsec1" secret)
         (user-error "An ncryptsec key needs a password on a terminal; use an nsec or a bunker URL"))
        ((not (or (nnnostr-data-hex-id-p secret)
                  (string-match-p (rx string-start "nsec1" (+ (in "02-9ac-hj-np-z")) string-end)
                                  secret)
                  (string-prefix-p "bunker://" secret)))
         (user-error "The Nostr key in auth-source is not a hex key, an nsec or a bunker URL"))))

(defun nnnostr-data--secret (npub)
  "Return the checked secret key or bunker URL of NPUB from auth-source.
Turn off the auth-source cache, so the secret does not stay in memory."
  (let* ((auth-source-do-cache nil)
         (secret (auth-source-pick-first-password :host "nostr" :user npub)))
    (nnnostr-data--check-secret secret)
    secret))

(defun nnnostr-data-publish (event npub relays &optional outbox)
  "Sign EVENT with the key of NPUB, publish it to RELAYS, and return it signed.
With OUTBOX, also publish to your write relays and to the read relays
of each person in a p tag (NIP-65).
The key comes from auth-source now, and goes to nak only through
NOSTR_SECRET_KEY.  Error messages never show the key."
  (unless (or relays outbox)
    (user-error "No relays to publish to"))
  (let* ((secret (nnnostr-data--secret npub))
         (pubkey (nnnostr-data-decode npub))
         (signed (with-temp-buffer
                   (insert (nnnostr-data--run-nak
                            (concat (nnnostr-data-event-json event) "\n")
                            (append (list "event") (and outbox (list "--outbox")) relays)
                            secret))
                   (car (nnnostr-data-parse-lines)))))
    (unless (equal (alist-get 'pubkey signed) pubkey)
      (error "The nak event command did not sign with the key of %s" npub))
    signed))

(defun nnnostr-data-note (content &optional parent relay)
  "Return an unsigned kind 1 note with CONTENT, as an event alist.
When PARENT is an event, the note replies to it, with RELAY as hint.
nak fills in the pubkey, id and signature when it signs."
  (list (cons 'kind 1)
        (cons 'created_at (truncate (float-time)))
        (cons 'tags (and parent (nnnostr-data-reply-tags parent (or relay ""))))
        (cons 'content content)))

(defun nnnostr-data-follow-list (follows pubkey follow)
  "Return a new follow list made from the follow list event FOLLOWS.
Add PUBKEY when FOLLOW is non-nil, and remove it otherwise.  Keep every
other tag and the content as they are, since a new list replaces the
old one.  FOLLOWS may be nil for a first list.
See NIP-02: https://github.com/nostr-protocol/nips/blob/master/02.md"
  (let* ((tags (alist-get 'tags follows))
         (followed (member pubkey (nnnostr-data-follows follows)))
         (others (seq-remove (lambda (tag) (and (equal (car tag) "p") (equal (nth 1 tag) pubkey)))
                             tags)))
    (cond ((and follow followed) (user-error "You follow this person already"))
          ((not (or follow followed)) (user-error "You do not follow this person")))
    (list (cons 'kind 3)
          (cons 'created_at (truncate (float-time)))
          (cons 'tags (if follow (append tags (list (list "p" pubkey))) others))
          (cons 'content (or (alist-get 'content follows) "")))))

(defun nnnostr-data-reaction (event content relay)
  "Return an unsigned reaction to EVENT with CONTENT, such as \"+\".
RELAY is a hint for where EVENT is, or \"\".
See NIP-25: https://github.com/nostr-protocol/nips/blob/master/25.md"
  (list (cons 'kind 7)
        (cons 'created_at (truncate (float-time)))
        (cons 'tags (list (list "e" (alist-get 'id event) relay)
                          (list "p" (alist-get 'pubkey event))))
        (cons 'content content)))

(defun nnnostr-data-hashtags (event)
  "Return the hashtags of EVENT from its \"t\" tags, each once.
Hashtags are lowercase, on one line, and without commas.
See NIP-24: https://github.com/nostr-protocol/nips/blob/master/24.md"
  (delete-dups
   (delq nil (mapcar (lambda (tag)
                       (and (equal (car tag) "t")
                            (nnnostr-data--clean-name
                             (downcase (string-replace "," " " (or (nth 1 tag) ""))))))
                     (alist-get 'tags event)))))

(defun nnnostr-data-event-json (event)
  "Return EVENT as a one-line JSON string.
EVENT is an alist as returned by `nnnostr-data-req'.  Its tags are
lists, and `json-serialize' writes lists as objects, so turn the
tags into vectors first."
  (let ((tags (vconcat (mapcar #'vconcat (alist-get 'tags event)))))
    (json-serialize (cons (cons 'tags tags) (assq-delete-all 'tags (copy-alist event))))))

(defun nnnostr-data-hex-id-p (object)
  "Return non-nil if OBJECT is an event id or public key in hex.
That is 64 lowercase hex characters."
  (and (stringp object)
       (string-match-p (rx string-start (= 64 (in "0-9a-f")) string-end) object)))

(defun nnnostr-data--marked-p (tag)
  "Return non-nil if the \"e\" TAG has a marker."
  (let ((marker (nth 3 tag)))
    (and (stringp marker) (not (string-empty-p marker)))))

(defun nnnostr-data--marked-id (e-tags marker)
  "Return the id of the first tag in E-TAGS with MARKER."
  (nth 1 (seq-find (lambda (tag) (equal (nth 3 tag) marker)) e-tags)))

(defun nnnostr-data--thread-tag-ids (e-tags)
  "Return the root and reply ids of E-TAGS, root first.
Use only marked tags if any tag has a marker.  Otherwise use the
deprecated positional rule: one tag is the reply; with more, the
first is the root and the last is the reply."
  (if (seq-some #'nnnostr-data--marked-p e-tags)
      (list (nnnostr-data--marked-id e-tags "root")
            (nnnostr-data--marked-id e-tags "reply"))
    (list (nth 1 (car e-tags))
          (nth 1 (car (last e-tags))))))

(defun nnnostr-data-thread-ids (event)
  "Return the ids of the notes that EVENT replies to, root first.
Return nil when EVENT is not a reply.  Drop ids that are not valid.
See NIP-10: https://github.com/nostr-protocol/nips/blob/master/10.md"
  (let ((e-tags (seq-filter (lambda (tag) (equal (car tag) "e"))
                            (alist-get 'tags event))))
    (delete-dups (seq-filter #'nnnostr-data-hex-id-p
                             (nnnostr-data--thread-tag-ids e-tags)))))

(defun nnnostr-data-latest (events)
  "Return the newest of EVENTS.  On a tie, the event with the lowest id wins.
See NIP-01 on replaceable events:
https://github.com/nostr-protocol/nips/blob/master/01.md"
  (car (sort (copy-sequence events)
             (lambda (event other)
               (let ((time (alist-get 'created_at event))
                     (other-time (alist-get 'created_at other)))
                 (or (> time other-time)
                     (and (= time other-time)
                          (string< (alist-get 'id event) (alist-get 'id other)))))))))

(defun nnnostr-data--clean-name (name)
  "Return NAME on one line, at most 64 characters, or nil if it is empty."
  (when (stringp name)
    (let ((clean (string-trim (replace-regexp-in-string (rx (+ cntrl)) " " name))))
      (unless (string-empty-p clean)
        (truncate-string-to-width clean 64)))))

(defun nnnostr-data-profile-name (event)
  "Return the name in the kind 0 profile EVENT, or nil if it has none.
Prefer display_name, then name.  The content comes from a relay, so a
profile that is not a JSON object has no name.
See NIP-24: https://github.com/nostr-protocol/nips/blob/master/24.md"
  (let ((profile (condition-case nil
                     (json-parse-string (alist-get 'content event) :object-type 'alist)
                   (json-error nil))))
    (when (listp profile)
      (or (nnnostr-data--clean-name (alist-get 'display_name profile))
          (nnnostr-data--clean-name (alist-get 'name profile))))))

(provide 'nnnostr-data)

;;; nnnostr-data.el ends here
