#!/usr/bin/env bash
# Verify that ~/.emacs.d actually loads and behaves, before trusting a change.
#
# Two modes, because neither alone is sufficient:
#
#   daemon  -- `emacs --fg-daemon' loads early-init.el and init.el exactly the
#              way a real session does.  This is the only faithful check: it is
#              what reproduced the ":straight unrecognized keyword" bug that
#              `emacs -Q --batch' hid.  It builds no frame, so it cannot reach
#              `display-graphic-p' branches.
#   gui     -- `emacs -Q' loading the init files by hand with display-graphic-p
#              stubbed to t, purely to reach those branches.  Less faithful
#              (-Q suppresses package.el activation), so it only runs the
#              assertions that the daemon structurally cannot.
#
# Mutable session state is backed up and restored, so repeat runs do not
# clobber persp.state, bookmarks, history, etc.  straight's build-cache is
# shared with any running Emacs; run this when that is acceptable.
#
# Usage: ./test-config.sh [daemon|gui|all]      (default: all)
# Exit status is non-zero if any assertion fails.

set -uo pipefail

ED="${HOME}/.emacs.d"
MODE="${1:-all}"
SOCK="cfgtest$$"
LOG="$(mktemp /tmp/cfgtest-log-XXXXXX)"
BK="$(mktemp -d /tmp/cfgtest-state-XXXXXX)"
STARTUP_TIMEOUT=240

STATE_FILES=(persp.state bookmarks recentf helm-adaptive-history
             projectile-bookmarks.eld .org-id-locations org-clock-save.el)

PASS=0; FAIL=0
declare -a FAILURES=()

ok()   { PASS=$((PASS+1)); printf '  \033[32mPASS\033[0m  %s\n' "$1"; }
bad()  { FAIL=$((FAIL+1)); FAILURES+=("$1"); printf '  \033[31mFAIL\033[0m  %s\n' "$1"
         printf '          want: %s\n          got : %s\n' "$2" "$3"; }

backup_state() {
  for f in "${STATE_FILES[@]}"; do
    [ -e "$ED/$f" ] && cp -a "$ED/$f" "$BK/$(echo "$f" | tr / _)" 2>/dev/null
  done
}
restore_state() {
  local restored=0
  for f in "${STATE_FILES[@]}"; do
    local b="$BK/$(echo "$f" | tr / _)"
    if [ -e "$b" ] && ! cmp -s "$b" "$ED/$f"; then
      cp -a "$b" "$ED/$f"; restored=$((restored+1))
      echo "  (restored $f -- the test run had modified it)"
    fi
  done
  [ "$restored" -eq 0 ] && echo "  (no session state was modified)"
}

# ---------------------------------------------------------------- daemon mode

ev() { emacsclient -s "$SOCK" --eval "$1" 2>&1 | head -1; }

assert_eq() { # name expr want
  local got; got="$(ev "$2")"
  [ "$got" = "$3" ] && ok "$1" || bad "$1" "$3" "$got"
}
assert_log_absent() { # name pattern
  # Known pre-existing failures, present on unmodified master too, excluded
  # by name so they stay visible rather than silently swallowed:
  #   org-persist--refresh-gc-lock -- org-persist timer, (wrong-type-argument listp \...)
  local n; n="$(grep -iE "$2" "$LOG" | grep -vcF "org-persist--refresh-gc-lock")"
  [ "$n" = "0" ] && ok "$1" || bad "$1" "0 occurrences" "$n (see $LOG)"
}

run_daemon_mode() {
  echo "=== daemon mode: faithful startup ==="
  backup_state
  emacs --fg-daemon="$SOCK" >"$LOG" 2>&1 &
  local pid=$!

  local i=0
  while [ $i -lt "$STARTUP_TIMEOUT" ]; do
    emacsclient -s "$SOCK" --eval t >/dev/null 2>&1 && break
    kill -0 "$pid" 2>/dev/null || { echo "  daemon died during init; log: $LOG"; tail -20 "$LOG"; FAIL=$((FAIL+1)); return; }
    sleep 1; i=$((i+1))
  done
  if [ $i -ge "$STARTUP_TIMEOUT" ]; then
    echo "  daemon never came up within ${STARTUP_TIMEOUT}s; log: $LOG"; FAIL=$((FAIL+1)); return
  fi
  echo "  daemon up after ${i}s"

  # Stop it writing session state when we kill it.
  ev '(setq kill-emacs-hook nil)' >/dev/null

  echo "--- package system"
  assert_eq ":straight keyword registered" \
    '(if (and (boundp (quote use-package-keywords)) (memq :straight use-package-keywords)) "y" "n")' '"y"'
  assert_eq "straight :straight handler defined" \
    '(if (fboundp (quote use-package-handler/:straight)) "y" "n")' '"y"'
  assert_log_absent "no unrecognized use-package keywords" "unrecognized keyword"
  assert_log_absent "no void-function errors"               "void-function"
  assert_log_absent "no void-variable errors"               "void-variable"
  assert_log_absent "no wrong-type-argument errors"         "wrong-type-argument"
  assert_log_absent "no 'cannot open load file'"            "cannot open load file"

  echo "--- global modes that must be on"
  for m in global-auto-revert-mode global-hl-line-mode which-key-mode \
           winner-mode global-undo-tree-mode display-time-mode \
           smartparens-global-mode editorconfig-mode persp-mode \
           global-company-mode show-paren-mode; do
    assert_eq "$m on" "(if (bound-and-true-p $m) \"y\" \"n\")" '"y"'
  done

  echo "--- appearance"
  assert_eq "modus-operandi loaded" '(if (memq (quote modus-operandi) custom-enabled-themes) "y" "n")' '"y"'

  echo "--- keybindings"
  assert_eq "global C-c m -> agent-shell" \
    '(format "%s" (global-key-binding (kbd "C-c m")))' '"agent-shell-anthropic-start-claude-code"'
  assert_eq "global C-c C-c unbound" '(format "%s" (global-key-binding (kbd "C-c C-c")))' '"nil"'
  assert_eq "C-x g -> magit-status" '(format "%s" (global-key-binding (kbd "C-x g")))' '"magit-status"'

  echo "--- org integrity"
  assert_eq "org capture templates parse" \
    '(if (consp org-capture-templates) "y" "n")' '"y"'
  assert_eq "main-agenda readable" '(if (file-readable-p main-agenda) "y" "n")' '"y"'
  assert_eq "mu4e contact filter is a function" '(if (functionp mu4e-contact-process-function) "y" "n")' '"y"'

  # The GUI-only branch in smartparens' :config,
  #   (when (display-graphic-p) (setf (map-elt sp-paredit-bindings "M-[") ...))
  # needs map.el loaded for the setf expander, and this config is
  # interpreted, so it resolves at run time.  A frameless daemon skips the
  # branch, so check its precondition and re-run the form under a local
  # stub.  (Stubbing display-graphic-p *globally* and loading init is not
  # an option: org-msg then calls color-values and dies with "Window
  # system frame should be used", aborting the load.)
  echo "--- GUI-only branch precondition"
  assert_eq "map.el loaded (setf (map-elt ..)) expander" \
    '(if (featurep (quote map)) "y" "n")' '"y"'
  assert_eq "smartparens M-[ form evaluates" \
    '(progn (require (quote cl-lib))
            (cl-letf (((symbol-function (quote display-graphic-p)) (lambda (&rest _) t)))
              (condition-case e
                  (progn (when (display-graphic-p)
                           (setf (map-elt sp-paredit-bindings "M-[") (function sp-wrap-square)))
                         "ok")
                (error (error-message-string e)))))' '"ok"'

  echo "--- deferral (informational, not asserted)"
  for f in org mu4e emms pdf-tools yasnippet merlin elfeed slack vterm ein proof-general; do
    printf '  %-14s loaded=%s\n' "$f" "$(ev "(featurep (quote $f))")"
  done

  echo "--- timing"
  echo "  emacs-init-time: $(ev '(emacs-init-time)')"

  ev '(kill-emacs)' >/dev/null 2>&1
  sleep 2; kill -0 "$pid" 2>/dev/null && kill "$pid" 2>/dev/null
  restore_state
}

# ------------------------------------------------------------------- gui mode

run_gui_mode() {
  echo
  echo "=== gui mode: branches a frameless daemon cannot reach ==="
  backup_state
  local out; out="$(mktemp /tmp/cfgtest-gui-XXXXXX)"
  emacs -Q --batch --eval "
(progn
  (setq user-emacs-directory \"$ED/\")
  (advice-add 'display-graphic-p :override (lambda (&rest _) t))
  (when (file-exists-p \"$ED/early-init.el\") (load \"$ED/early-init.el\" nil t))
  (load \"$ED/init.el\" nil t)
  (setq kill-emacs-hook nil)
  (princ (format \"map-loaded:%s\n\" (featurep 'map)))
  (princ (format \"sp-wrap-square-bound:%s\n\"
                 (and (boundp 'sp-paredit-bindings)
                      (equal (cdr (assoc \"M-[\" sp-paredit-bindings)) 'sp-wrap-square))))
  (princ (format \"straight-kw:%s\n\" (and (boundp 'use-package-keywords)
                                           (and (memq :straight use-package-keywords) t)))))
" >"$out" 2>&1

  if grep -qiE "unrecognized keyword" "$out"; then
    bad "gui: no unrecognized keywords" "none" "$(grep -ciE 'unrecognized keyword' "$out") found"
  else
    ok "gui: no unrecognized keywords"
  fi
  local m s
  m="$(grep -o 'map-loaded:[a-z]*' "$out" | cut -d: -f2)"
  s="$(grep -o 'sp-wrap-square-bound:[a-z]*' "$out" | cut -d: -f2)"
  [ "$m" = "t" ] && ok "gui: map.el available for (setf (map-elt ...))" \
                 || bad "gui: map.el available for (setf (map-elt ...))" "t" "${m:-<no output>}"
  [ "$s" = "t" ] && ok "gui: smartparens M-[ bound to sp-wrap-square" \
                 || bad "gui: smartparens M-[ bound to sp-wrap-square" "t" "${s:-<no output>}"
  grep -iE "error|void" "$out" | grep -viE "no-error|without error" | head -5
  restore_state
}

# ----------------------------------------------------------------------- main

echo "config under test: $ED   (branch: $(git -C "$ED" branch --show-current 2>/dev/null))"
echo

case "$MODE" in
  daemon|all) run_daemon_mode ;;
  gui)
    echo "gui mode was removed: globally overriding display-graphic-p makes"
    echo "org-msg call color-values, which errors in batch and aborts the"
    echo "load, so it tested nothing.  The GUI-only branch is covered from"
    echo "inside the daemon instead -- see 'GUI-only branch precondition'."
    exit 2 ;;
  *) echo "usage: $0 [daemon|all]"; exit 2 ;;
esac

echo
echo "================  $PASS passed, $FAIL failed  ================"
if [ "$FAIL" -ne 0 ]; then
  printf 'failed:\n'; for f in "${FAILURES[@]}"; do printf '  - %s\n' "$f"; done
  echo "daemon log kept at: $LOG"
  exit 1
fi
rm -f "$LOG"
exit 0
