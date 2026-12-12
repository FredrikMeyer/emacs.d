#!/bin/sh
set -eu

root=$(CDPATH= cd -- "$(dirname -- "$0")/../.." && pwd)
image=emacs-config-fresh-install
log=$(mktemp)
trap 'rm -f "$log"' EXIT HUP INT TERM

docker build -t "$image" -f "$root/tests/fresh-install/Dockerfile" "$root/tests/fresh-install"
status=0
docker run --rm -v "$root:/source:ro" "$image" sh -eu -c '
  mkdir "$HOME/.emacs.d"
  cp /source/early-init.el /source/init.el /source/custom.el "$HOME/.emacs.d/"
  cp -R /source/lisp /source/snippets "$HOME/.emacs.d/"
  emacsclient --alternate-editor="" --eval "(progn (load \"/source/tests/fresh-install/check.el\" nil t) t)"
' >"$log" 2>&1 || status=$?
cat "$log"
if grep -E '[^[:space:]]+\.el:[0-9]+(:[0-9]+)?: Error:|Error in package--load-files-for-activation:' "$log"; then
  echo "Package compilation or activation failed." >&2
  status=1
fi
exit "$status"
