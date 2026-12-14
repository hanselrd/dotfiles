#!/bin/sh
set -eu

dry_run=false
verbose=false

usage() {
  cat << 'EOF'
Usage: nix-install [OPTION]...
Install nix and related tooling

  -n, --dry-run   Perform a trial run without making changes
  -v, --verbose   Enable verbose logging
  -h, --help      Show this help
EOF
}

run() {
  if [ "$verbose" = true ]; then
    printf '%s\n' "$*"
  fi
  if [ "$dry_run" != true ]; then
    "$@"
  fi
}

while [ $# -gt 0 ]; do
  case "$1" in
  -n | --dry-run) dry_run=true ;;
  -v | --verbose) verbose=true ;;
  -h | --help)
    usage
    exit 0
    ;;
  *)
    usage >&2
    exit 2
    ;;
  esac
  shift
done

tmp=$(mktemp "${TMPDIR:-/tmp}/nix-install.XXXXXX")
trap 'rm -f "$tmp"' EXIT

run curl -Lo "$tmp" https://nixos.org/nix/install
run chmod +x "$tmp"
run "$tmp" --no-daemon
