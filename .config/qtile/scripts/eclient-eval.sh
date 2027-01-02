#!/usr/bin/env sh
# launch emacs but also eval
exec emacsclient -a false -n -c -F "'(name . \"floating\")" --eval "$1"
