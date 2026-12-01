#!/usr/bin/env bash

RUN_EMACS_BIN="${RUN_EMACS_BIN:-}"

OS_ID=unknown
if command -v osid &>/dev/null; then
  OS_ID=$(osid)
else
  echo "Error: osid is required. Install it or ensure it is in your PATH." >&2
  exit 1
fi

# devemacs can change RUN_EMACS_BIN
if ! [[ -f "$RUN_EMACS_BIN" ]]; then
  # RUN_EMACS_BIN="/opt/local/$USER/$OS_ID/emacs/branch-master/bin/emacs"
  # RUN_EMACS_BIN="/opt/local/$USER/$OS_ID/emacs/branch-emacs-31/bin/emacs"
  # RUN_EMACS_BIN="/opt/local/$USER/$OS_ID/emacs/tag-emacs-31.1/bin/emacs"
  RUN_EMACS_BIN="/usr/bin/emacs"
  EMACS_D="$HOME/.emacs-use-package.d/"

  # RUN_EMACS_BIN="/opt/local/$USER/$OS_ID/emacs/branch-master/bin/emacs"
  # EMACS_D="$HOME/.emacs-elpaca.d/"

  # RUN_EMACS_BIN="/opt/local/$USER/$OS_ID/emacs/branch-master/bin/emacs"
  # EMACS_D="$HOME/.emacs-straight.d/"

  # RUN_EMACS_BIN="/opt/local/$USER/$OS_ID/emacs/branch-emacs-31/bin/emacs"
  # EMACS_D="$HOME/.emacs-straight.d/"

  # RUN_EMACS_BIN="/opt/local/$USER/$OS_ID/emacs/tag-emacs-31.1/bin/emacs"
  # EMACS_D="$HOME/.emacs-straight.d/"

  # RUN_EMACS_BIN="/opt/local/$USER/$OS_ID/emacs/branch-master/bin/emacs"
  # EMACS_D="$HOME/.emacs-use-package.d/"

  # RUN_EMACS_BIN="/usr/bin/emacs"
  # EMACS_D="$HOME/.emacs-use-package.d/"
  #
  # RUN_EMACS_BIN="/opt/local/$USER/$OS_ID/emacs/branch-master/bin/emacs"
  # EMACS_D="$HOME/.emacs-master.d/"
  #
  # RUN_EMACS_BIN="/opt/local/$USER/$OS_ID/emacs/branch-emacs-31/bin/emacs"
  # EMACS_D="$HOME/.emacs-master.d/"
fi

# echo "[INFO] Emacs binary: $RUN_EMACS_BIN"
if ! [[ -f "$RUN_EMACS_BIN" ]]; then
  echo "Error: The Emacs binary does not exist: $RUN_EMACS_BIN" >&2
  exit 1
fi

if ! [[ -d "$EMACS_D" ]]; then
  echo "Error: The Emacs user directory does not exist: '$EMACS_D'" >&2
  exit 1
else
  export EMACSNATIVELOADPATH="$EMACS_D/var/eln-cache/:"
fi
