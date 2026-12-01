relay_port := "10547"

default:
    @just --list

# Run an in-memory test relay on ws://localhost:10547.
relay:
    nak serve --port {{relay_port}}

# Print the text of one NIP, for example: just nip 10
nip number:
    nak nip {{number}}

# Clone reference repositories to read, not to run.
refs:
    mkdir -p docs/refs
    test -d docs/refs/nips || git clone --depth 1 https://github.com/nostr-protocol/nips docs/refs/nips
    test -d docs/refs/nak || git clone --depth 1 https://github.com/fiatjaf/nak docs/refs/nak
    test -d docs/refs/emacs-nostr-publish || git clone --depth 1 https://github.com/941design/emacs-nostr-publish docs/refs/emacs-nostr-publish
    test -d docs/refs/mastodon.el || git clone --depth 1 https://codeberg.org/martianh/mastodon.el docs/refs/mastodon.el
    test -d docs/refs/ement.el || git clone --depth 1 https://github.com/alphapapa/ement.el docs/refs/ement.el

# Update every reference clone to its latest commit.
refs-update:
    for repo in docs/refs/*/; do git -C "$repo" pull --ff-only; done

# Byte-compile with warnings as errors, checkdoc, then tests.
check:
    emacs -Q --batch -L . --eval '(setq byte-compile-error-on-warn t)' -f batch-byte-compile *.el
    emacs -Q --batch -L . --eval '(dolist (file (file-expand-wildcards "*.el")) (checkdoc-file file))'
    just test

test:
    emacs -Q --batch -L . -l nnnostr-tests.el -f ert-run-tests-batch-and-exit
