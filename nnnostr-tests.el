;;; nnnostr-tests.el --- Tests for nnnostr -*- lexical-binding: t; -*-

;;; Commentary:

;; Run with `just test'.  Tests that need a relay start their own
;; `nak serve' on port 10548 with test/events.jsonl, and skip when nak
;; is missing.
;;
;; Live tests read from public relays and never post.  They run only
;; with NNNOSTR_TEST_LIVE=1, for example with `just test-live'.
;;
;; test/events.jsonl holds three notes, two profiles and a follow list
;; signed with the public test key 01, and one note by test key 02:
;;   NOSTR_SECRET_KEY=01 nak event --ts 1700000000 -c 'fixture one' </dev/null
;;   NOSTR_SECRET_KEY=01 nak event --ts 1700000100 -c 'fixture two' </dev/null
;;   NOSTR_SECRET_KEY=01 nak event --ts 1700000200 -c 'a reply' \
;;     -t 'e=35589e880e77b5673dea1b7ff57cd71591bcb58d5b50b01b94066ce703c454c2;;root' </dev/null
;;   NOSTR_SECRET_KEY=01 nak event -k 0 --ts 1700000050 -c '{"name":"old name"}' </dev/null
;;   NOSTR_SECRET_KEY=01 nak event -k 0 --ts 1700000300 \
;;     -c '{"name":"testkey","display_name":"Test Key 01"}' </dev/null
;;   NOSTR_SECRET_KEY=01 nak event -k 3 --ts 1700000400 -c '' -t 'p=not-a-key' \
;;     -p 3bf0c63fcb93463407af97a5e5ee64fa883d107ef9e558472c4eb9aaaefa459d </dev/null
;;   NOSTR_SECRET_KEY=02 nak event --ts 1700000500 \
;;     -c 'hello test key 01, this mentions you' \
;;     -p 79be667ef9dcbbac55a06295ce870b07029bfcdb2dce28d959f2815b16f81798 </dev/null

;;; Code:

(require 'ert)
(require 'cl-lib)
(require 'nnnostr-data)
(require 'nnnostr)

(defconst nnnostr-tests--directory
  (file-name-directory (or load-file-name buffer-file-name))
  "Directory of this file.")

(defconst nnnostr-tests--relay "ws://localhost:10548"
  "URL of the test relay.")

(defun nnnostr-tests--start-relay ()
  "Start nak serve on port 10548 with the fixture events.
Return the process once the relay listens."
  (let ((process (make-process
                  :name "nnnostr-test-relay"
                  :buffer (generate-new-buffer " *nnnostr-test-relay*")
                  :command (list "nak" "serve" "--port" "10548" "--events"
                                 (expand-file-name "test/events.jsonl"
                                                   nnnostr-tests--directory))
                  :connection-type 'pipe)))
    (with-timeout (10 (delete-process process)
                      (error "The test relay did not start"))
      (while (not (with-current-buffer (process-buffer process)
                    (string-search "relay running" (buffer-string))))
        (accept-process-output process 0.1)))
    process))

(defmacro nnnostr-tests--with-relay (&rest body)
  "Run BODY while the test relay runs."
  (let ((process (make-symbol "process")))
    `(let ((,process (nnnostr-tests--start-relay)))
       (unwind-protect (progn ,@body)
         (delete-process ,process)
         (kill-buffer (process-buffer ,process))))))

(ert-deftest nnnostr-data-req-returns-events ()
  "Return every stored event that matches, parsed into alists."
  (skip-unless (executable-find "nak"))
  (nnnostr-tests--with-relay
   (let ((events (nnnostr-data-req '((kinds . [1])) (list nnnostr-tests--relay))))
     (should (equal (sort (mapcar (lambda (event) (alist-get 'content event)) events)
                          #'string<)
                    '("a reply" "fixture one" "fixture two" "hello test key 01, this mentions you")))
     (should (member "35589e880e77b5673dea1b7ff57cd71591bcb58d5b50b01b94066ce703c454c2"
                     (mapcar (lambda (event) (alist-get 'id event)) events))))))

(ert-deftest nnnostr-data-req-signals-when-relay-is-down ()
  "Signal an error with nak's own message when no relay answers."
  (skip-unless (executable-find "nak"))
  (let ((err (should-error (nnnostr-data-req '((kinds . [1]))
                                             '("ws://localhost:10549")))))
    (should (string-search "failed to connect" (error-message-string err)))))

(ert-deftest nnnostr-data-req-runs-nak-without-key ()
  "Never pass the user's NOSTR_SECRET_KEY to a read."
  (let ((process-environment (cons "NOSTR_SECRET_KEY=secret" process-environment))
        (seen 'not-called))
    (cl-letf (((symbol-function 'executable-find) (lambda (_) "/bin/nak"))
              ((symbol-function 'make-process)
               (lambda (&rest _) (setq seen (getenv "NOSTR_SECRET_KEY")) (error "Stop here"))))
      (should-error (nnnostr-data-req '((kinds . [1])) (list nnnostr-tests--relay))))
    (should-not seen)))

(ert-deftest nnnostr-data-req-requires-nak ()
  "Signal a `user-error' that says nak is needed when it is missing."
  (let* ((nnnostr-nak-program "nnnostr-no-such-program")
         (err (should-error (nnnostr-data-req '((kinds . [1]))
                                              (list nnnostr-tests--relay))
                            :type 'user-error)))
    (should (string-search "nnnostr needs it" (error-message-string err)))))

(defconst nnnostr-tests--live-relays '("wss://relay.damus.io" "wss://nos.lol")
  "Public relays for live tests, the ones nak itself falls back to.")

(defconst nnnostr-tests--live-pubkey
  "3bf0c63fcb93463407af97a5e5ee64fa883d107ef9e558472c4eb9aaaefa459d"
  "A public key with many notes, the example key in NIP-19 and nak help.")

(ert-deftest nnnostr-data-req-live ()
  "Read a few real notes from public relays, without posting."
  (skip-unless (and (equal (getenv "NNNOSTR_TEST_LIVE") "1")
                    (executable-find "nak")))
  (let ((events (nnnostr-data-req `((kinds . [1])
                                    (authors . [,nnnostr-tests--live-pubkey])
                                    (limit . 3))
                                  nnnostr-tests--live-relays)))
    (should events)
    (dolist (event events)
      (should (nnnostr-data-hex-id-p (alist-get 'id event)))
      (should (equal (alist-get 'kind event) 1))
      (should (equal (alist-get 'pubkey event) nnnostr-tests--live-pubkey)))))

(defconst nnnostr-tests--root (make-string 64 ?a)
  "A valid event id used as a thread root.")

(defconst nnnostr-tests--parent (make-string 64 ?b)
  "A valid event id used as a direct parent.")

(defconst nnnostr-tests--other (make-string 64 ?c)
  "A valid event id used as a mention.")

(defconst nnnostr-tests--alice (make-string 64 ?d)
  "A public key in hex for reply and name tests.")

(defconst nnnostr-tests--bob (make-string 64 ?e)
  "Another public key in hex for reply and name tests.")

(defun nnnostr-tests--note (&rest tags)
  "Return a kind 1 event alist with TAGS."
  `((kind . 1) (tags . ,tags) (content . "hello")))

(ert-deftest nnnostr-data-thread-ids-not-a-reply ()
  "Return nil for a note without \"e\" tags."
  (should-not (nnnostr-data-thread-ids (nnnostr-tests--note)))
  (should-not (nnnostr-data-thread-ids
               (nnnostr-tests--note '("p" "79be667ef9dcbbac55a06295ce870b07029bfcdb2dce28d959f2815b16f81798")))))

(ert-deftest nnnostr-data-thread-ids-marked-root ()
  "Return the root alone for a direct reply to the root."
  (should (equal (nnnostr-data-thread-ids
                  (nnnostr-tests--note `("e" ,nnnostr-tests--root "" "root")))
                 (list nnnostr-tests--root))))

(ert-deftest nnnostr-data-thread-ids-marked-root-and-reply ()
  "Return root then parent, whatever the tag order."
  (should (equal (nnnostr-data-thread-ids
                  (nnnostr-tests--note `("e" ,nnnostr-tests--parent "" "reply")
                                       `("e" ,nnnostr-tests--other)
                                       `("e" ,nnnostr-tests--root "" "root")))
                 (list nnnostr-tests--root nnnostr-tests--parent))))

(ert-deftest nnnostr-data-thread-ids-unknown-marker-is-not-a-reply ()
  "Never read a tag with an unknown marker as a positional reply."
  (should-not (nnnostr-data-thread-ids
               (nnnostr-tests--note `("e" ,nnnostr-tests--other "" "mention")))))

(ert-deftest nnnostr-data-thread-ids-positional ()
  "Read old unmarked tags by position: first is root, last is reply."
  (should (equal (nnnostr-data-thread-ids
                  (nnnostr-tests--note `("e" ,nnnostr-tests--parent)))
                 (list nnnostr-tests--parent)))
  (should (equal (nnnostr-data-thread-ids
                  (nnnostr-tests--note `("e" ,nnnostr-tests--root)
                                       `("e" ,nnnostr-tests--other)
                                       `("e" ,nnnostr-tests--parent)))
                 (list nnnostr-tests--root nnnostr-tests--parent))))

(ert-deftest nnnostr-data-thread-ids-drops-bad-ids ()
  "Drop ids that are not 64 lowercase hex characters."
  (should-not (nnnostr-data-thread-ids
               (nnnostr-tests--note '("e" "abc> <evil@x" "" "root")))))

(defun nnnostr-tests--event (id created-at &optional content)
  "Return a kind 1 event with ID made of one hex digit, CREATED-AT and CONTENT."
  `((id . ,(make-string 64 id)) (pubkey . ,(make-string 64 ?f))
    (created_at . ,created-at) (kind . 1)
    (tags . (("e" ,nnnostr-tests--root "" "root")))
    (content . ,(or content "hello")) (sig . ,(make-string 128 ?0))))

(defmacro nnnostr-tests--with-store (&rest body)
  "Run BODY with `nnnostr-directory' set to a new temporary directory."
  (let ((directory (make-symbol "directory")))
    `(let* ((,directory (file-name-as-directory (make-temp-file "nnnostr-test-" t)))
            (nnnostr-directory ,directory))
       (unwind-protect (progn ,@body)
         (delete-directory ,directory t)))))

(defun nnnostr-tests--numbers (entries)
  "Return an alist of (FIRST-ID-CHARACTER . NUMBER) for ENTRIES."
  (mapcar (lambda (entry) (cons (aref (alist-get 'id (cdr entry)) 0) (car entry)))
          entries))

(ert-deftest nnnostr-store-numbers-new-notes-oldest-first ()
  "Number new notes by time, then id, and store each note once."
  (nnnostr-tests--with-store
   (should (equal (nnnostr-tests--numbers
                   (nnnostr--store-add "g" (list (nnnostr-tests--event ?3 300)
                                                 (nnnostr-tests--event ?2 100)
                                                 (nnnostr-tests--event ?1 100)
                                                 (nnnostr-tests--event ?3 300))))
                  '((?1 . 1) (?2 . 2) (?3 . 3))))))

(ert-deftest nnnostr-store-keeps-numbers-across-fetches ()
  "Keep known numbers, and give a late old note the next number."
  (nnnostr-tests--with-store
   (nnnostr--store-add "g" (list (nnnostr-tests--event ?1 100) (nnnostr-tests--event ?2 200)))
   (should (equal (nnnostr-tests--numbers
                   (nnnostr--store-add "g" (list (nnnostr-tests--event ?2 200)
                                                 (nnnostr-tests--event ?0 50))))
                  '((?1 . 1) (?2 . 2) (?0 . 3))))
   (should (equal (nnnostr-tests--numbers (nnnostr--store-read "g"))
                  '((?1 . 1) (?2 . 2) (?0 . 3))))))

(ert-deftest nnnostr-store-round-trips-events ()
  "Read back the same event, with tags and non-ASCII text intact."
  (nnnostr-tests--with-store
   (let ((event (nnnostr-tests--event ?1 100 "नमस्ते, tab\there \"quoted\"")))
     (nnnostr--store-add "g" (list event))
     (let ((stored (cdr (car (nnnostr--store-read "g")))))
       (dolist (key '(id pubkey created_at kind tags content sig))
         (should (equal (alist-get key stored) (alist-get key event))))))))

(ert-deftest nnnostr-store-fails-on-a-bad-line ()
  "Signal an error, never renumber, when the file has a bad line."
  (nnnostr-tests--with-store
   (nnnostr--store-add "g" (list (nnnostr-tests--event ?1 100)))
   (write-region "{broken\n" nil (nnnostr--store-file "g") t 'silent)
   (should-error (nnnostr--store-read "g") :type 'json-error)))

(defconst nnnostr-tests--npub
  "npub10xlxvlhemja6c4dqv22uapctqupfhlxm9h8z3k2e72q4k9hcz7vqpkge6d"
  "The npub of the public test key 01, which signed the fixtures.")

(defmacro nnnostr-tests--with-backend (relays &rest body)
  "Run BODY with an empty store, RELAYS and a fresh server buffer.
Opening and closing servers changes nnoo state and sets server
variables globally, so give BODY its own copy of both."
  (declare (indent 1))
  `(nnnostr-tests--with-store
    (let ((nnoo-state-alist (copy-tree nnoo-state-alist))
          (nnnostr-relays ,relays)
          (nnnostr-fetch-limit nnnostr-fetch-limit)
          (nnnostr-status-string nnnostr-status-string)
          (nnnostr--names (make-hash-table :test #'equal))
          (nnnostr--nevents (make-hash-table :test #'equal))
          (nnnostr--npubs (make-hash-table :test #'equal))
          (nnnostr-npub nil)
          (nnnostr-outbox nil)
          (nnnostr-fetch-days nnnostr-fetch-days)
          (nnnostr-follows nil)
          (nntp-server-buffer (generate-new-buffer " *nnnostr-test-server*")))
      (unwind-protect (progn ,@body)
        (kill-buffer nntp-server-buffer)))))

(defun nnnostr-tests--server-text ()
  "Return the text of `nntp-server-buffer'."
  (with-current-buffer nntp-server-buffer (buffer-string)))

(ert-deftest nnnostr-backend-reads-a-group ()
  "Create and scan a group, then build NOV lines and articles with threads."
  (skip-unless (executable-find "nak"))
  (nnnostr-tests--with-relay
   (nnnostr-tests--with-backend (list nnnostr-tests--relay)
     (should (nnnostr-request-create-group nnnostr-tests--npub))
     (should (nnnostr-request-scan nnnostr-tests--npub))
     (should (nnnostr-request-group nnnostr-tests--npub))
     (should (equal (nnnostr-tests--server-text)
                    (format "211 3 1 3 %S\n" nnnostr-tests--npub)))
     (should (eq (nnnostr-retrieve-headers '(1 2 3) nnnostr-tests--npub) 'nov))
     (let ((fields (mapcar (lambda (line) (split-string line "\t"))
                           (split-string (nnnostr-tests--server-text) "\n" t))))
       (should (equal (mapcar #'cadr fields) '("fixture one" "fixture two" "a reply")))
       (should (equal (nth 2 (car fields))
                      (concat "Test Key 01 <" nnnostr-tests--npub "@nostr>")))
       (should (equal (nth 5 (nth 2 fields))
                      "<35589e880e77b5673dea1b7ff57cd71591bcb58d5b50b01b94066ce703c454c2@nostr>")))
     (should (equal (nnnostr-request-article 3 nnnostr-tests--npub)
                    (cons nnnostr-tests--npub 3)))
     (should (string-search "\nReferences: <35589e88" (nnnostr-tests--server-text)))
     (should (string-search "\nX-Nostr-Reply-To: https://njump.me/nevent1" (nnnostr-tests--server-text)))
     (should (string-match (rx "\nArchived-At: <" (group (+ (not ">"))) ">\n") (nnnostr-tests--server-text)))
     (should (string-suffix-p (concat "\n\na reply\n\nLink: " (match-string 1 (nnnostr-tests--server-text)) "\n")
                              (nnnostr-tests--server-text)))
     (should (equal (nnnostr-request-article
                     "<f0ceb8f83765c8634d215278951ae4f9d8161a295eaae9de070d68536c15857d@nostr>"
                     nnnostr-tests--npub)
                    (cons nnnostr-tests--npub 2))))))

(ert-deftest nnnostr-backend-reports-errors ()
  "Keep the reason as the status message when a scan or a create fails."
  (skip-unless (executable-find "nak"))
  (nnnostr-tests--with-backend '("ws://localhost:10549")
    (should-not (nnnostr-request-create-group "not-an-npub"))
    (should (string-search "decode" nnnostr-status-string))
    (should-not (file-exists-p (nnnostr--store-file "not-an-npub")))
    (nnnostr-request-scan nnnostr-tests--npub)
    (should (string-search "make the group again" nnnostr-status-string))
    (should (nnnostr-request-create-group nnnostr-tests--npub))
    (nnnostr-request-scan nnnostr-tests--npub)
    (should (string-search "failed to connect" nnnostr-status-string))))

(ert-deftest nnnostr-backend-lists-groups-from-files ()
  "List each group file as an active line, without the network."
  (nnnostr-tests--with-backend nil
    (make-directory (file-name-directory (nnnostr--store-file "npub1empty")) t)
    (write-region "" nil (nnnostr--store-file "npub1empty") nil 'silent)
    (nnnostr--store-add "npub1two" (list (nnnostr-tests--event ?1 100)
                                         (nnnostr-tests--event ?2 200)))
    (should (nnnostr-request-list))
    (should (equal (sort (split-string (nnnostr-tests--server-text) "\n" t) #'string<)
                   '("\"npub1empty\" 0 1 y" "\"npub1two\" 2 1 y")))))

(ert-deftest nnnostr-backend-answers-gnus-request-list ()
  "Answer `gnus-request-list', which Gnus calls on its first start."
  (nnnostr-tests--with-backend nil
    (should (gnus-request-list '(nnnostr "")))))

(ert-deftest nnnostr-backend-keeps-servers-apart ()
  "Never list or scan a group of one server from another server."
  (nnnostr-tests--with-backend nil
    (let ((directory nnnostr-directory))
      (nnnostr-open-server "a" `((nnnostr-directory ,directory)))
      (nnnostr--store-add "npub1one" (list (nnnostr-tests--event ?1 100)))
      (nnnostr-open-server "b" `((nnnostr-directory ,directory)))
      (should (nnnostr-request-list "b"))
      (should (equal (nnnostr-tests--server-text) ""))
      (should (nnnostr-request-list "a"))
      (should (equal (nnnostr-tests--server-text) "\"npub1one\" 1 1 y\n")))))

(ert-deftest nnnostr-backend-keeps-only-the-group-author ()
  "Drop events from other authors or of other kinds that a relay sends."
  (let ((mine (nnnostr-tests--event ?1 100))
        (other (cons '(pubkey . "other") (nnnostr-tests--event ?2 100)))
        (profile (cons '(kind . 0) (nnnostr-tests--event ?3 100))))
    (should (equal (nnnostr--by-author (list mine other profile) 1 (make-string 64 ?f))
                   (list mine)))))

(defun nnnostr-tests--profile (content &optional created-at id)
  "Return a kind 0 event with CONTENT, CREATED-AT and an ID of one hex digit."
  `((id . ,(make-string 64 (or id ?1))) (kind . 0)
    (created_at . ,(or created-at 100)) (content . ,content)))

(ert-deftest nnnostr-data-profile-name-prefers-display-name ()
  "Use display_name, then name, as NIP-24 describes."
  (should (equal (nnnostr-data-profile-name
                  (nnnostr-tests--profile "{\"name\":\"a\",\"display_name\":\"Big A\"}"))
                 "Big A"))
  (should (equal (nnnostr-data-profile-name
                  (nnnostr-tests--profile "{\"name\":\"a\",\"display_name\":\"\"}"))
                 "a")))

(ert-deftest nnnostr-data-profile-name-survives-bad-profiles ()
  "Return nil for content that is not a JSON object with a name."
  (dolist (content '("not json" "[\"a\"]" "\"a\"" "{}" "{\"name\":42}"))
    (should-not (nnnostr-data-profile-name (nnnostr-tests--profile content)))))

(ert-deftest nnnostr-data-profile-name-cleans-the-name ()
  "Put the name on one line and cut it to 64 characters."
  (should (equal (nnnostr-data-profile-name
                  (nnnostr-tests--profile "{\"name\":\" two\\nlines\\tand\\u0007bell \"}"))
                 "two lines and bell"))
  (should (= (length (nnnostr-data-profile-name
                      (nnnostr-tests--profile (format "{\"name\":\"%s\"}" (make-string 100 ?x)))))
             64)))

(ert-deftest nnnostr-data-latest-picks-the-newest ()
  "Pick the newest event, and the lowest id on a tie (NIP-01)."
  (should (equal (alist-get 'content (nnnostr-data-latest
                                      (list (nnnostr-tests--profile "old" 100 ?1)
                                            (nnnostr-tests--profile "new" 200 ?2))))
                 "new"))
  (should (equal (alist-get 'content (nnnostr-data-latest
                                      (list (nnnostr-tests--profile "high id" 100 ?b)
                                            (nnnostr-tests--profile "low id" 100 ?a))))
                 "low id")))

(ert-deftest nnnostr-backend-fetches-names-in-one-call ()
  "Fetch the names of many new authors in one call, each from its own profile."
  (let ((nnnostr--names (make-hash-table :test #'equal))
        (calls 0))
    (puthash nnnostr-tests--bob "Known" nnnostr--names)
    (cl-letf (((symbol-function 'nnnostr-data-req)
               (lambda (filter &rest _)
                 (setq calls (1+ calls))
                 (should (equal (alist-get 'authors filter) (vector nnnostr-tests--alice nnnostr-tests--root)))
                 (list `((kind . 0) (pubkey . ,nnnostr-tests--alice) (id . "1") (created_at . 1)
                         (content . "{\"name\":\"old\"}"))
                       `((kind . 0) (pubkey . ,nnnostr-tests--alice) (id . "2") (created_at . 2)
                         (content . "{\"name\":\"Alice\"}"))
                       `((kind . 0) (pubkey . ,nnnostr-tests--other) (id . "3") (created_at . 3)
                         (content . "{\"name\":\"Intruder\"}"))))))
      (nnnostr--fetch-names (list nnnostr-tests--alice nnnostr-tests--bob nnnostr-tests--alice
                                  nnnostr-tests--root)))
    (should (= calls 1))
    (should (equal (gethash nnnostr-tests--alice nnnostr--names) "Alice"))
    (should (equal (gethash nnnostr-tests--bob nnnostr--names) "Known"))
    (should-not (gethash nnnostr-tests--root nnnostr--names))
    (should-not (gethash nnnostr-tests--other nnnostr--names))))

(ert-deftest nnnostr-backend-from-quotes-special-names ()
  "Quote a name with special characters, through `message-make-from'."
  (let ((nnnostr--names (make-hash-table :test #'equal))
        (nnnostr--npubs (make-hash-table :test #'equal))
        (event (nnnostr-tests--event ?1 100)))
    (should (equal (nnnostr--from event) (alist-get 'pubkey event)))
    (puthash (alist-get 'pubkey event) "npub1x" nnnostr--npubs)
    (should (equal (nnnostr--from event) "npub1x"))
    (puthash (alist-get 'pubkey event) "Ann \"The\" <Admin>" nnnostr--names)
    (should (equal (nnnostr--from event)
                   "\"Ann \\\"The\\\" <Admin>\" <npub1x@nostr>"))))

(ert-deftest nnnostr-backend-names-groups-by-server ()
  "Put the server in the group name, so two servers never share a name."
  (should (equal (gnus-group-prefixed-name "npub1x" '(nnnostr "local"))
                 "nnnostr+local:npub1x"))
  (should (equal (gnus-group-prefixed-name "npub1x" '(nnnostr ""))
                 "nnnostr:npub1x")))

(defconst nnnostr-tests--naddr
  "naddr1qqyxywr9xfnrjdfeqyghwumn8ghj7enfv96x5ctx9e3k7mgzyqalp33lewf5vdq847t6te0wvnags0gs0mu72kz8938tn24wlfze6qcyqqq823c7hkr3c"
  "A kind 30023 article address by fiatjaf.")

(ert-deftest nnnostr-data-web-url-uses-the-default ()
  "Open links without a kind entry on the default page."
  (skip-unless (executable-find "nak"))
  (should (equal (nnnostr-data-web-url (concat "nostr:" nnnostr-tests--npub))
                 (concat "https://njump.me/" nnnostr-tests--npub))))

(ert-deftest nnnostr-data-web-url-uses-the-kind ()
  "Open an naddr on the page for its kind."
  (skip-unless (executable-find "nak"))
  (let ((nnnostr-web-urls '((30023 . "https://example.org/a/%s")
                            (t . "https://njump.me/%s"))))
    (should (equal (nnnostr-data-web-url (concat "nostr:" nnnostr-tests--naddr))
                   (concat "https://example.org/a/" nnnostr-tests--naddr)))))

(ert-deftest nnnostr-data-web-url-refuses-nsec ()
  "Never decode or open a link that holds a secret key."
  (cl-letf (((symbol-function 'nnnostr-data-decode)
             (lambda (_) (error "Must not decode an nsec"))))
    (should-error (nnnostr-data-web-url "nostr:nsec1vl029mgpspedva04g90vltkh6fvh240zqtv9k0t9af8935ke9laqsnlfe5")
                  :type 'user-error)))

(ert-deftest nnnostr-links-open-through-browse-url ()
  "Send nostr: links to nnnostr, and make them buttons in articles."
  (should (eq (browse-url-select-handler (concat "nostr:" nnnostr-tests--naddr))
              #'nnnostr-browse-url))
  (should (assoc nnnostr-link-regexp gnus-button-alist))
  (should (string-match-p nnnostr-link-regexp (concat "see nostr:" nnnostr-tests--naddr " here")))
  (should-not (string-match-p nnnostr-link-regexp "nostr:nsec1vl029mgpspedva04g90vltkh6fvh240zqtv9k0t9af8935ke9laqsnlfe5")))

(ert-deftest nnnostr-backend-finds-links-in-text ()
  "Find each nostr: link once, in order, and never an nsec."
  (should (equal (nnnostr--links (format "a nostr:%s b nostr:%s nostr:nsec1abc c nostr:%s"
                                         nnnostr-tests--naddr nnnostr-tests--npub
                                         nnnostr-tests--naddr))
                 (list (concat "nostr:" nnnostr-tests--naddr)
                       (concat "nostr:" nnnostr-tests--npub)))))

(ert-deftest nnnostr-data-hashtags-from-t-tags ()
  "Read t tags as lowercase hashtags on one line, each once."
  (should (equal (nnnostr-data-hashtags
                  `((tags . (("t" "Emacs") ("p" ,(make-string 64 ?f)) ("t" "emacs")
                             ("t" "gnus,\nKeywords: x") ("t")))))
                 '("emacs" "gnus  keywords: x"))))

(ert-deftest nnnostr-backend-article-has-keywords ()
  "Put the hashtags of a note in a Keywords header."
  (cl-letf (((symbol-function 'nnnostr--link-headers) (lambda (&rest _) ""))
            ((symbol-function 'nnnostr--cache-codes) #'ignore)
            ((symbol-function 'nnnostr-data-web-url) (lambda (&rest _) "https://x")))
    (with-temp-buffer
      (nnnostr--insert-article "npub1x" 1 (cons '(tags . (("t" "nostr") ("t" "emacs")))
                                                (nnnostr-tests--event ?1 100)))
      (should (string-search "\nKeywords: nostr, emacs\n" (buffer-string))))))

(ert-deftest nnnostr-backend-link-feeds-browse-url ()
  "Let Gnus collect the web page of the note from the body."
  (with-current-buffer (get-buffer-create " *nnnostr-test-article*")
    (unwind-protect
        (progn
          (gnus-article-mode)
          (let ((inhibit-read-only t))
            (insert "From: x\nArchived-At: <https://njump.me/nevent1abc>\n\n"
                    "hello\n\nLink: https://njump.me/nevent1abc\n"))
          (let ((gnus-article-buffer (current-buffer)))
            (gnus-article-add-buttons))
          (article-goto-body)
          (backward-char)
          (should (equal (gnus-collect-urls) '("https://njump.me/nevent1abc"))))
      (kill-buffer))))

(defconst nnnostr-tests--fiatjaf-npub
  "npub180cvv07tjdrrgpa0j7j7tmnyl2yr6yr7l8j4s3evf6u64th6gkwsyjh6w6"
  "The npub that the fixture follow list follows.")

(ert-deftest nnnostr-data-follows-reads-p-tags ()
  "Return each valid p tag key once, and drop others."
  (should (equal (nnnostr-data-follows
                  `((tags . (("p" "not-a-key") ("p" ,nnnostr-tests--live-pubkey)
                             ("e" ,nnnostr-tests--root) ("p" ,nnnostr-tests--live-pubkey)))))
                 (list nnnostr-tests--live-pubkey))))

(ert-deftest nnnostr-data-npubs-in-one-call ()
  "Turn several keys into npubs, in order."
  (skip-unless (executable-find "nak"))
  (should (equal (nnnostr-data-npubs
                  (list nnnostr-tests--live-pubkey
                        "79be667ef9dcbbac55a06295ce870b07029bfcdb2dce28d959f2815b16f81798"))
                 (list nnnostr-tests--fiatjaf-npub nnnostr-tests--npub)))
  (should-not (nnnostr-data-npubs nil)))

(ert-deftest nnnostr-backend-makes-groups-for-follows ()
  "Make a group for each person in the follow list and in `nnnostr-follows'."
  (skip-unless (executable-find "nak"))
  (nnnostr-tests--with-relay
   (nnnostr-tests--with-backend (list nnnostr-tests--relay)
     (let ((nnnostr-npub nnnostr-tests--npub)
           (nnnostr-follows (list nnnostr-tests--npub)))
       (should (nnnostr-request-newgroups nil))
       (should (equal (sort (split-string (nnnostr-tests--server-text) "\n" t) #'string<)
                      (sort (list (format "%S 0 1 y" nnnostr-tests--fiatjaf-npub)
                                  (format "%S 0 1 y" nnnostr-tests--npub)
                                  "\"mentions\" 0 1 y")
                            #'string<)))))))

(ert-deftest nnnostr-backend-keeps-only-real-mentions ()
  "Keep notes by others that tag you, and drop what a relay should not send."
  (let* ((me "79be667ef9dcbbac55a06295ce870b07029bfcdb2dce28d959f2815b16f81798")
         (mention `((kind . 1) (pubkey . ,nnnostr-tests--alice) (tags . (("p" ,me)))))
         (mine `((kind . 1) (pubkey . ,me) (tags . (("p" ,me)))))
         (untagged `((kind . 1) (pubkey . ,nnnostr-tests--alice) (tags)))
         (profile `((kind . 0) (pubkey . ,nnnostr-tests--alice) (tags . (("p" ,me))))))
    (nnnostr-tests--with-backend '("ws://r")
      (let ((nnnostr-npub nnnostr-tests--npub))
        (cl-letf (((symbol-function 'nnnostr-data-decode) (lambda (_) me))
                  ((symbol-function 'nnnostr-data-req)
                   (lambda (filter &rest _)
                     (should (equal (alist-get '\#p filter) (vector me)))
                     (list mention mine untagged profile))))
          (should (equal (nnnostr--mentions) (list mention))))))))

(ert-deftest nnnostr-backend-reads-mentions ()
  "Make a mentions group with nnnostr-npub, and fill it with notes that tag you."
  (skip-unless (executable-find "nak"))
  (nnnostr-tests--with-relay
   (nnnostr-tests--with-backend (list nnnostr-tests--relay)
     (let ((nnnostr-npub nnnostr-tests--npub))
       (should (nnnostr-request-newgroups nil))
       (should (string-search "\"mentions\" 0 1 y" (nnnostr-tests--server-text)))
       (should (nnnostr-request-scan nnnostr-mentions-group))
       (let ((entries (nnnostr--store-read nnnostr-mentions-group)))
         (should (equal (mapcar (lambda (entry) (alist-get 'content (cdr entry))) entries)
                        '("hello test key 01, this mentions you"))))))))

(ert-deftest nnnostr-backend-rejects-bad-follows ()
  "Report an entry of `nnnostr-follows' that is not an npub, and still list."
  (skip-unless (executable-find "nak"))
  (nnnostr-tests--with-backend nil
    (let ((nnnostr-follows '("not-an-npub")))
      (should (nnnostr-request-newgroups nil))
      (should (string-search "decode" nnnostr-status-string))
      (should (equal (nnnostr-tests--server-text) "")))))

(ert-deftest nnnostr-data-nevents-in-one-call ()
  "Encode several events in one call, the same as one at a time."
  (skip-unless (executable-find "nak"))
  (should (equal (nnnostr-data-nevents
                  (list (cons "051dd65249647ca198e619991fc73e4f0b7cfdb73debe9b913f5fc02865610b8"
                              nnnostr-tests--live-pubkey)
                        (cons "5ae46aa26afccf1474e3e95f24c69a11ef6929057509fd7e1e913e81a42cb901" nil))
                  "wss://nos.lol")
                 '("nevent1qqsq28wk2fykgl9pnrnpnxglculy7zmulkmnm6lfhyfltlqzsetppwqpp4mhxue69uhkummn9ekx7mqzyqalp33lewf5vdq847t6te0wvnags0gs0mu72kz8938tn24wlfze6zcetqu"
                   "nevent1qqs94er25f40enc5wn37jheyc6dprmmf9yzh2z0a0c0fz05p5sktjqgpp4mhxue69uhkummn9ekx7mq0lxguy")))
  (should-not (nnnostr-data-nevents nil "wss://nos.lol")))

(ert-deftest nnnostr-backend-encodes-a-summary-in-one-call ()
  "Encode a whole summary and its parents once, then open articles without nak."
  (nnnostr-tests--with-backend '("wss://relay.example")
    (let ((calls 0)
          (events (mapcar (lambda (line) (json-parse-string line :object-type 'alist
                                                            :array-type 'list))
                          (seq-take (split-string (with-temp-buffer
                                                    (insert-file-contents
                                                     (expand-file-name "test/events.jsonl"
                                                                       nnnostr-tests--directory))
                                                    (buffer-string))
                                                  "\n" t)
                                    3))))
      (make-directory (file-name-directory (nnnostr--store-file "npub1x")) t)
      (nnnostr--store-add "npub1x" events)
      (cl-letf (((symbol-function 'nnnostr-data-npubs)
                 (lambda (pubkeys) (mapcar (lambda (pubkey) (concat "npub1" (substring pubkey 0 4))) pubkeys)))
                ((symbol-function 'nnnostr-data-nevents)
                 (lambda (pointers _relay)
                   (when pointers (setq calls (1+ calls)))
                   (mapcar (lambda (pointer) (concat "nevent1" (substring (car pointer) 0 8)))
                           pointers)))
                ((symbol-function 'nnnostr-data-web-url)
                 (lambda (link &rest _) (concat "https://web/" link))))
        (should (eq (nnnostr-retrieve-headers '(1 2 3) "npub1x") 'nov))
        (should (= calls 1))
        (should (= (hash-table-count nnnostr--nevents) 3))
        (should (equal (nnnostr-request-article 3 "npub1x") '("npub1x" . 3)))
        (should (= calls 1))
        (should (string-search "\nArchived-At: <https://web/nevent1155a15dc>\n"
                               (nnnostr-tests--server-text)))
        (should (string-search "\nX-Nostr-Reply-To: https://web/nevent135589e88\n"
                               (nnnostr-tests--server-text)))))))

(ert-deftest nnnostr-data-note-without-parent ()
  "Make a new note with no tags, which serializes as an empty array."
  (let ((note (nnnostr-data-note "hello")))
    (should (equal (alist-get 'kind note) 1))
    (should (integerp (alist-get 'created_at note)))
    (should-not (alist-get 'tags note))
    (should (string-search "\"tags\":[]" (nnnostr-data-event-json note)))))

(ert-deftest nnnostr-data-note-replies-to-a-root ()
  "Reply to a note that starts a thread: one root e tag and its author."
  (let ((parent `((id . ,nnnostr-tests--parent) (pubkey . ,nnnostr-tests--alice) (tags))))
    (should (equal (alist-get 'tags (nnnostr-data-note "hi" parent "wss://r"))
                   `(("e" ,nnnostr-tests--parent "wss://r" "root" ,nnnostr-tests--alice)
                     ("p" ,nnnostr-tests--alice))))))

(ert-deftest nnnostr-data-note-replies-in-a-thread ()
  "Reply deep in a thread: root and reply e tags, and every p tag once."
  (let* ((parent `((id . ,nnnostr-tests--parent) (pubkey . ,nnnostr-tests--alice)
                   (tags . (("e" ,nnnostr-tests--root "" "root")
                            ("p" ,nnnostr-tests--bob) ("p" ,nnnostr-tests--alice)
                            ("p" "not-a-key")))))
         (reply (nnnostr-data-note "hi" parent)))
    (should (equal (alist-get 'tags reply)
                   `(("e" ,nnnostr-tests--root "" "root")
                     ("e" ,nnnostr-tests--parent "" "reply" ,nnnostr-tests--alice)
                     ("p" ,nnnostr-tests--alice) ("p" ,nnnostr-tests--bob))))
    (should (equal (nnnostr-data-thread-ids reply)
                   (list nnnostr-tests--root nnnostr-tests--parent)))))

(defconst nnnostr-tests--secret (concat (make-string 63 ?0) "1")
  "The public test key 01, as the 64 character hex that nnnostr accepts.")

(defmacro nnnostr-tests--with-secret (secret &rest body)
  "Run BODY while auth-source answers every lookup with SECRET."
  (declare (indent 1))
  `(cl-letf (((symbol-function 'auth-source-pick-first-password)
              (lambda (&rest _) ,secret)))
     ,@body))

(defmacro nnnostr-tests--with-fake-nak (script &rest body)
  "Run BODY with `nnnostr-nak-program' set to a shell SCRIPT."
  (declare (indent 1))
  (let ((file (make-symbol "file")))
    `(let ((,file (make-temp-file "nnnostr-fake-nak-")))
       (unwind-protect
           (progn
             (with-temp-file ,file (insert "#!/bin/sh\n" ,script "\n"))
             (set-file-modes ,file #o700)
             (let ((nnnostr-nak-program ,file))
               ,@body))
         (delete-file ,file)))))

(ert-deftest nnnostr-data-publish-signs-and-publishes ()
  "Sign with the key from auth-source and publish to the relay."
  (skip-unless (executable-find "nak"))
  (nnnostr-tests--with-relay
   (nnnostr-tests--with-secret nnnostr-tests--secret
     (let ((signed (nnnostr-data-publish (nnnostr-data-note "published by a test")
                                         nnnostr-tests--npub (list nnnostr-tests--relay))))
       (should (equal (alist-get 'pubkey signed)
                      "79be667ef9dcbbac55a06295ce870b07029bfcdb2dce28d959f2815b16f81798"))
       (should (equal (alist-get 'content
                                 (car (nnnostr-data-req `((ids . [,(alist-get 'id signed)]))
                                                        (list nnnostr-tests--relay))))
                      "published by a test"))))))

(ert-deftest nnnostr-data-publish-refuses-bad-keys-before-nak ()
  "Never run nak without a usable key, and never show the key."
  (cl-letf (((symbol-function 'make-process) (lambda (&rest _) (error "Must not run nak"))))
    (dolist (secret '(nil "" "abc" "ncryptsec1qgq0" "nsec1BAD" "npub1xyz"))
      (nnnostr-tests--with-secret secret
        (let ((err (should-error (nnnostr-data-publish (nnnostr-data-note "x") "npub1x" '("ws://r"))
                                 :type 'user-error)))
          (when (and secret (not (string-empty-p secret)))
            (should-not (string-search secret (error-message-string err)))))))
    (should-error (nnnostr-data-publish (nnnostr-data-note "x") "npub1x" nil) :type 'user-error)))

(ert-deftest nnnostr-data-publish-hides-the-key-in-nak-errors ()
  "Replace the key in nak's error text, which echoes a bad bunker URL."
  (skip-unless (executable-find "nak"))
  (let ((secret "bunker://notakey?relay=ws://localhost:10549&secret=topsecret123"))
    (nnnostr-tests--with-secret secret
      (let ((message (error-message-string
                      (should-error (nnnostr-data-publish (nnnostr-data-note "x") nnnostr-tests--npub
                                                          '("ws://localhost:10549"))))))
        (should (string-search "[secret]" message))
        (should-not (string-search "topsecret123" message))))))

(ert-deftest nnnostr-data-publish-stops-after-the-timeout ()
  "Stop nak when it takes longer than `nnnostr-nak-timeout'."
  (skip-unless (executable-find "nak"))
  (nnnostr-tests--with-secret nnnostr-tests--secret
    (let ((nnnostr-nak-timeout 1)
          (npub nnnostr-tests--npub)
          (start (float-time)))
      (cl-letf (((symbol-function 'nnnostr-data-decode) (lambda (_) "79be")))
        (nnnostr-tests--with-fake-nak "sleep 10"
          (should (string-search "more than 1 seconds"
                                 (error-message-string
                                  (should-error (nnnostr-data-publish (nnnostr-data-note "x") npub
                                                                      '("ws://r")))))))
        (should (< (- (float-time) start) 5))))))

(ert-deftest nnnostr-data-req-stops-after-the-timeout ()
  "Stop a read that hangs, so Emacs never freezes on a silent relay."
  (let ((nnnostr-nak-timeout 1)
        (start (float-time)))
    (nnnostr-tests--with-fake-nak "sleep 10"
      (should (string-search "more than 1 seconds"
                             (error-message-string
                              (should-error (nnnostr-data-req '((kinds . [1])) '("ws://r")))))))
    (should (< (- (float-time) start) 5))))

(ert-deftest nnnostr-data-publish-checks-the-signer ()
  "Fail when the event comes back signed by another key."
  (nnnostr-tests--with-secret nnnostr-tests--secret
    (cl-letf (((symbol-function 'nnnostr-data-decode) (lambda (_) "79be")))
      (nnnostr-tests--with-fake-nak "cat >/dev/null; echo '{\"kind\":1,\"pubkey\":\"other\"}'"
        (should (string-search "did not sign"
                               (error-message-string
                                (should-error (nnnostr-data-publish (nnnostr-data-note "x")
                                                                    "npub1x" '("ws://r"))))))))))

(defun nnnostr-tests--draft (references body)
  "Insert a draft as Gnus hands it to request-post, with REFERENCES and BODY."
  (insert "Newsgroups: " nnnostr-tests--npub "\nSubject: Re: x\n"
          (if references (format "References: %s\n" references) "")
          "MIME-Version: 1.0\nContent-Type: text/plain; charset=utf-8\n"
          "Content-Transfer-Encoding: quoted-printable\n\n" body "\n"))

(defun nnnostr-tests--fixture-events ()
  "Return the events of the fixture file."
  (with-temp-buffer
    (insert-file-contents (expand-file-name "test/events.jsonl" nnnostr-tests--directory))
    (nnnostr-data-parse-lines)))

(ert-deftest nnnostr-backend-declares-posting ()
  "Declare the post ability, so f and a in a group post through nnnostr."
  (should (memq 'post (assoc "nnnostr" gnus-valid-select-methods))))

(ert-deftest nnnostr-backend-reads-the-draft-body ()
  "Decode the MIME body of a draft back to plain text."
  (with-temp-buffer
    (nnnostr-tests--draft nil "namaste =E0=A4=A8=E0=A4=AE=E0=A4=B8=E0=A5=8D=E0=A4=A4=E0=A5=87\nline two")
    (should (equal (nnnostr--draft-body) "namaste नमस्ते\nline two")))
  (with-temp-buffer
    (insert "Newsgroups: npub1x\nSubject: x\n\nplain text\n")
    (should (equal (nnnostr--draft-body) "plain text"))))

(ert-deftest nnnostr-backend-posts-a-reply ()
  "Publish a draft as a NIP-10 reply to the note in References."
  (skip-unless (executable-find "nak"))
  (nnnostr-tests--with-relay
   (nnnostr-tests--with-backend (list nnnostr-tests--relay)
     (nnnostr-tests--with-secret nnnostr-tests--secret
       (let ((nnnostr-npub nnnostr-tests--npub)
             (root "35589e880e77b5673dea1b7ff57cd71591bcb58d5b50b01b94066ce703c454c2"))
         (make-directory (file-name-directory (nnnostr--store-file nnnostr-tests--npub)) t)
         (nnnostr--store-add nnnostr-tests--npub (nnnostr-tests--fixture-events))
         (cl-letf (((symbol-function 'yes-or-no-p) (lambda (_) t)))
           (with-temp-buffer
             (nnnostr-tests--draft (format "<%s@nostr>" root) "my reply")
             (should (eq (nnnostr-request-post) t))))
         (let ((replies (nnnostr-data-req `((\#e . [,root])) (list nnnostr-tests--relay))))
           (should (member "my reply" (mapcar (lambda (event) (alist-get 'content event)) replies)))))))))

(ert-deftest nnnostr-backend-post-asks-first ()
  "Publish nothing when the answer is no, and say why."
  (nnnostr-tests--with-backend '("ws://r")
    (let ((nnnostr-npub nnnostr-tests--npub))
      (cl-letf (((symbol-function 'yes-or-no-p) (lambda (_) nil))
                ((symbol-function 'make-process) (lambda (&rest _) (error "Must not run nak"))))
        (with-temp-buffer
          (nnnostr-tests--draft nil "a new note")
          (should-not (nnnostr-request-post))
          (should (equal nnnostr-status-string "Not published")))))))

(ert-deftest nnnostr-backend-post-reports-problems ()
  "Report a missing nnnostr-npub and an unknown parent, and publish nothing."
  (nnnostr-tests--with-backend '("ws://r")
    (cl-letf (((symbol-function 'make-process) (lambda (&rest _) (error "Must not run nak"))))
      (with-temp-buffer
        (nnnostr-tests--draft nil "x")
        (should-not (nnnostr-request-post))
        (should (string-search "nnnostr-npub" nnnostr-status-string)))
      (let ((nnnostr-npub nnnostr-tests--npub))
        (with-temp-buffer
          (nnnostr-tests--draft (format "<%s@nostr>" (make-string 64 ?a)) "x")
          (should-not (nnnostr-request-post))
          (should (string-search "is not in group" nnnostr-status-string)))))))

(ert-deftest nnnostr-data-passes-outbox-to-nak ()
  "Pass --outbox to nak req only when asked."
  (let (calls)
    (cl-letf (((symbol-function 'nnnostr-data--run-nak)
               (lambda (_input arguments &optional _secret) (push arguments calls) "")))
      (nnnostr-data-req '((kinds . [1])) '("ws://r") t)
      (nnnostr-data-req '((kinds . [1])) '("ws://r")))
    (should (equal calls '(("req" "ws://r") ("req" "--outbox" "ws://r"))))))

(ert-deftest nnnostr-data-publish-passes-outbox-to-nak ()
  "Pass --outbox to nak event when asked, even with no extra relays."
  (nnnostr-tests--with-secret nnnostr-tests--secret
    (let (command)
      (cl-letf (((symbol-function 'nnnostr-data-decode) (lambda (_) "79be"))
                ((symbol-function 'make-process)
                 (lambda (&rest arguments)
                   (setq command (plist-get arguments :command))
                   (error "Stop before running"))))
        (should-error (nnnostr-data-publish (nnnostr-data-note "x") "npub1x" nil t))
        (should (equal (cdr command) '("event" "--outbox")))))))

(defconst nnnostr-tests--follows
  `((kind . 3) (content . "{\"old\":\"relay data\"}")
    (tags . (("p" ,nnnostr-tests--alice "wss://alice" "alice")
             ("t" "kept")
             ("p" "not-a-key"))))
  "A follow list with a petname, a foreign tag and a broken p tag.")

(ert-deftest nnnostr-data-follow-list-adds-and-keeps-everything ()
  "Add one p tag and keep every other tag and the content as they are."
  (let ((new (nnnostr-data-follow-list nnnostr-tests--follows nnnostr-tests--bob t)))
    (should (equal (alist-get 'kind new) 3))
    (should (equal (alist-get 'content new) "{\"old\":\"relay data\"}"))
    (should (equal (alist-get 'tags new)
                   (append (alist-get 'tags nnnostr-tests--follows)
                           (list (list "p" nnnostr-tests--bob)))))))

(ert-deftest nnnostr-data-follow-list-removes-only-one ()
  "Remove only the p tag of one person."
  (should (equal (alist-get 'tags (nnnostr-data-follow-list nnnostr-tests--follows
                                                            nnnostr-tests--alice nil))
                 '(("t" "kept") ("p" "not-a-key")))))

(ert-deftest nnnostr-data-follow-list-refuses-no-change ()
  "Refuse to follow twice or to unfollow a stranger, and start a first list."
  (should-error (nnnostr-data-follow-list nnnostr-tests--follows nnnostr-tests--alice t)
                :type 'user-error)
  (should-error (nnnostr-data-follow-list nnnostr-tests--follows nnnostr-tests--bob nil)
                :type 'user-error)
  (should (equal (alist-get 'tags (nnnostr-data-follow-list nil nnnostr-tests--bob t))
                 (list (list "p" nnnostr-tests--bob)))))

(ert-deftest nnnostr-data-reaction-tags-the-note-and-author ()
  "Make a kind 7 reaction with an e tag for the note and a p tag for its author."
  (let ((reaction (nnnostr-data-reaction `((id . ,nnnostr-tests--parent)
                                           (pubkey . ,nnnostr-tests--alice))
                                         "+" "wss://r")))
    (should (equal (alist-get 'kind reaction) 7))
    (should (equal (alist-get 'content reaction) "+"))
    (should (equal (alist-get 'tags reaction)
                   `(("e" ,nnnostr-tests--parent "wss://r") ("p" ,nnnostr-tests--alice))))))

(defmacro nnnostr-tests--at-note (event &rest body)
  "Run BODY as if point were on EVENT in an nnnostr summary buffer."
  (declare (indent 1))
  `(cl-letf (((symbol-function 'nnnostr--summary-event) (lambda () ,event)))
     ,@body))

(ert-deftest nnnostr-backend-follows-from-the-newest-list ()
  "Follow someone by publishing the newest list on the relay plus one person."
  (skip-unless (executable-find "nak"))
  (nnnostr-tests--with-relay
   (nnnostr-tests--with-backend (list nnnostr-tests--relay)
     (nnnostr-tests--with-secret nnnostr-tests--secret
       (let* ((nnnostr-npub nnnostr-tests--npub)
              (key02 "c6047f9441ed7d6d3045406e95c07cd85c778e4b8cef3ca7abac09b95c709ee5")
              summary)
         (cl-letf (((symbol-function 'nnnostr--confirm-publish)
                    (lambda (_event text) (setq summary text) t)))
           (nnnostr-tests--at-note `((pubkey . ,key02))
             (nnnostr-follow)))
         (should (equal summary "Your follow list goes from 1 to 2 people."))
         (let ((newest (nnnostr-data-latest
                        (nnnostr-data-req `((kinds . [3]) (authors . [,(nnnostr--pubkey nnnostr-npub)]))
                                          (list nnnostr-tests--relay)))))
           (should (equal (alist-get 'tags newest)
                          `(("p" "not-a-key")
                            ("p" ,nnnostr-tests--live-pubkey)
                            ("p" ,key02))))))))))

(ert-deftest nnnostr-backend-asks-before-a-first-follow-list ()
  "Ask before starting a new follow list, and publish nothing on no."
  (nnnostr-tests--with-backend '("ws://r")
    (let ((nnnostr-npub nnnostr-tests--npub))
      (cl-letf (((symbol-function 'nnnostr--pubkey) (lambda (_) nnnostr-tests--alice))
                ((symbol-function 'nnnostr-data-req) (lambda (&rest _) nil))
                ((symbol-function 'yes-or-no-p) (lambda (_) nil))
                ((symbol-function 'nnnostr--publish) (lambda (&rest _) (error "Must not publish"))))
        (nnnostr-tests--at-note `((pubkey . ,nnnostr-tests--bob))
          (should-error (nnnostr-follow) :type 'user-error))))))

(ert-deftest nnnostr-backend-reacts-to-the-note-at-point ()
  "Publish a like for the note at point."
  (skip-unless (executable-find "nak"))
  (nnnostr-tests--with-relay
   (nnnostr-tests--with-backend (list nnnostr-tests--relay)
     (nnnostr-tests--with-secret nnnostr-tests--secret
       (let ((nnnostr-npub nnnostr-tests--npub)
             (note (car (nnnostr-tests--fixture-events))))
         (cl-letf (((symbol-function 'yes-or-no-p) (lambda (_) t)))
           (nnnostr-tests--at-note note
             (nnnostr-react "+")))
         (let ((reactions (nnnostr-data-req `((kinds . [7]) (\#e . [,(alist-get 'id note)]))
                                            (list nnnostr-tests--relay))))
           (should (equal (mapcar (lambda (event) (alist-get 'content event)) reactions) '("+")))))))))

(ert-deftest nnnostr-backend-scan-filters ()
  "Use one filter for people with notes and one for new people, never one each."
  (let ((nnnostr-fetch-days 1))
    (cl-letf (((symbol-function 'float-time) (lambda (&rest _) 1000000.0)))
      (should (equal (nnnostr--scan-filters `((,nnnostr-tests--alice . 30000)
                                              (,nnnostr-tests--bob . 20000)
                                              (,nnnostr-tests--root . nil)
                                              (,nnnostr-tests--parent . nil))
                                            400 nnnostr-tests--other)
                     `(((kinds . [1]) (authors . [,nnnostr-tests--alice ,nnnostr-tests--bob])
                        (since . 26400))
                       ((kinds . [1]) (authors . [,nnnostr-tests--root ,nnnostr-tests--parent])
                        (since . 913600))
                       ((kinds . [1]) (\#p . [,nnnostr-tests--other]) (since . 400))))))
    (should (equal (nnnostr--scan-filters `((,nnnostr-tests--alice . 30000)) nil nil)
                   `(((kinds . [1]) (authors . [,nnnostr-tests--alice]) (since . 26400)))))))

(defmacro nnnostr-tests--counting-nak (counter &rest body)
  "Run BODY and count the nak runs in the variable COUNTER."
  (declare (indent 1))
  (let ((original (make-symbol "original")))
    `(let ((,original (symbol-function 'nnnostr-data--run-nak)))
       (cl-letf (((symbol-function 'nnnostr-data--run-nak)
                  (lambda (&rest arguments)
                    (setq ,counter (1+ ,counter))
                    (apply ,original arguments))))
         ,@body))))

(ert-deftest nnnostr-backend-scans-all-groups-in-few-runs ()
  "Fetch every group and mentions with three nak runs, then use since."
  (skip-unless (executable-find "nak"))
  (nnnostr-tests--with-relay
   (nnnostr-tests--with-backend (list nnnostr-tests--relay)
     (let ((nnnostr-npub nnnostr-tests--npub)
           (nnnostr-fetch-days 100000)
           (key02 "npub1ccz8l9zpa47k6vz9gphftsrumpw80rjt3nhnefat4symjhrsnmjs38mnyd")
           (runs 0))
       (dolist (group (list nnnostr-tests--npub key02 nnnostr-mentions-group))
         (nnnostr--make-group-file group))
       (nnnostr-tests--counting-nak runs
         (should (nnnostr-request-scan)))
       (should (= runs 3))
       (should (equal (length (nnnostr--store-read nnnostr-tests--npub)) 3))
       (should (equal (mapcar (lambda (entry) (alist-get 'content (cdr entry)))
                              (nnnostr--store-read key02))
                      '("hello test key 01, this mentions you")))
       (should (equal (length (nnnostr--store-read nnnostr-mentions-group)) 1))
       (let (filters)
         (cl-letf (((symbol-function 'nnnostr-data-req-filters)
                    (lambda (given &rest _) (setq filters given) nil)))
           (should (nnnostr-request-scan)))
         (should (equal (alist-get 'since (car filters)) (- 1700000500 3600))))))))

(ert-deftest nnnostr-backend-live ()
  "Read a real group from the default relays, without posting."
  (skip-unless (and (equal (getenv "NNNOSTR_TEST_LIVE") "1")
                    (executable-find "nak")))
  (nnnostr-tests--with-backend nnnostr-tests--live-relays
    (let ((npub "npub180cvv07tjdrrgpa0j7j7tmnyl2yr6yr7l8j4s3evf6u64th6gkwsyjh6w6")
          (nnnostr-outbox t))
      (should (nnnostr-request-create-group npub))
      (nnnostr-request-scan npub)
      (should (nnnostr-request-group npub))
      (should (string-match (rx string-start "211 " (group (+ digit))) (nnnostr-tests--server-text)))
      (should (> (string-to-number (match-string 1 (nnnostr-tests--server-text))) 0))
      (should (gethash nnnostr-tests--live-pubkey nnnostr--names)))))

(provide 'nnnostr-tests)

;;; nnnostr-tests.el ends here
