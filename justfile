relay_port := "10547"

# Public test key, as in nak's cli_test.go. Never use it outside nak serve.
test_key := "01"

default:
    @just --list

# Run an in-memory test relay on ws://localhost:10547.
serve:
    nak serve --port {{relay_port}}

# Query the local relay, for example: just req -k 1
[positional-arguments]
req *args:
    nak req "$@" ws://localhost:{{relay_port}}

# Publish a note to the local relay as the test key, for example: just event 'hello'
[positional-arguments]
event content *args:
    #!/usr/bin/env bash
    set -euo pipefail
    content="$1"
    shift
    for arg in "$@"; do case "$arg" in *://*) echo "event: only the local relay is allowed" >&2; exit 1;; esac; done
    NOSTR_SECRET_KEY={{test_key}} nak event -c "$content" "$@" ws://localhost:{{relay_port}}

# Print the text of one NIP, for example: just nip 10
nip number:
    nak nip {{number}}

# Clone reference repositories to read, not to run.
refs-clone:
    mkdir -p docs/refs
    test -d docs/refs/nips || git clone --depth 1 https://github.com/nostr-protocol/nips docs/refs/nips
    test -d docs/refs/nak || git clone --depth 1 https://github.com/fiatjaf/nak docs/refs/nak
    test -d docs/refs/emacs-nostr-publish || git clone --depth 1 https://github.com/941design/emacs-nostr-publish docs/refs/emacs-nostr-publish
    test -d docs/refs/mastodon.el || git clone --depth 1 https://codeberg.org/martianh/mastodon.el docs/refs/mastodon.el
    test -d docs/refs/ement.el || git clone --depth 1 https://github.com/alphapapa/ement.el docs/refs/ement.el

# Update every reference clone to its latest commit.
refs-pull:
    for repo in docs/refs/*/; do git -C "$repo" pull --ff-only; done

# Byte-compile with warnings as errors, checkdoc, package-lint, relint, then tests.
check: && test
    #!/usr/bin/env bash
    set -euo pipefail
    elpa=$(mktemp -d)
    trap 'rm -f ./*.elc; rm -rf "$elpa"' EXIT
    test -f tools/lint/relint.el || { echo "tools/lint is missing: copy package-lint.el, relint.el and xr.el there (not tracked in git)"; exit 1; }
    emacs -Q --batch -L . --eval '(setq byte-compile-error-on-warn t)' -f batch-byte-compile *.el
    checkdoc=$(emacs -Q --batch -L . --eval '(dolist (file (file-expand-wildcards "*.el")) (checkdoc-file file))' 2>&1)
    [ -z "$checkdoc" ] || { echo "$checkdoc"; exit 1; }
    emacs -Q --batch -L . -l tools/lint/package-lint.el \
        --eval "(setq package-user-dir \"$elpa\")" \
        --eval '(setq package-lint-main-file "nnnostr.el")' \
        -f package-lint-batch-and-exit nnnostr.el nnnostr-data.el
    emacs -Q --batch -L . -l tools/lint/xr.el -l tools/lint/relint.el -f relint-batch *.el

test:
    emacs -Q --batch -L . -l nnnostr-tests.el -f ert-run-tests-batch-and-exit

# Also run the read-only live tests against public relays.
test-live:
    NNNOSTR_TEST_LIVE=1 just test
