#!/usr/bin/env sh
# launch emacs
exec emacsclient -a false -n -c -F "'(name . \"floating\")"
