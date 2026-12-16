#!/bin/bash
set -eu
shellcheck "$0"
set -x

cd ~/.emacs.d || exit 1
find elpa/org-* -name '*.elc' -delete
emacs --batch -l init.el --eval "(progn (package-reinstall 'org))"
