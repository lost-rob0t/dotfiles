#!/usr/bin/env bash
# launch emacs
exec emacsclient -a false -n -c -F "'(name . \"org-capture\")" --eval "(org-capture)"
