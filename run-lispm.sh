#!/bin/sh
# Launch the patched LispM Desktop checkout with the shared dependencies.
# The display's scale comes from Emacs's `frame-scale-factor' (and the
# display server); no GDK scale is forced here.
exec env \
  GIT_CONFIG_COUNT=1 GIT_CONFIG_KEY_0=http.version GIT_CONFIG_VALUE_0=HTTP/1.1 \
  emacs --init-directory "$HOME/Lab/lispm-desktop" "$@"
