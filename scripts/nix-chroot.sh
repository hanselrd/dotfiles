#!/bin/sh
set -eu

dry_run=false
verbose=false
type=bindmnt
install_dir=${HOME}/.nix-chroot

usage() {
  cat << 'EOF'
Usage: nix-chroot [OPTION]... [DIRECTORY]
Create chroot environment in DIRECTORY to perform nix operations

  -n, --dry-run          Perform a trial run without making changes
  -v, --verbose          Enable verbose logging
  -t, --type TYPE        Set type of chroot environment (bindmnt, nix-user-chroot, proot)
                         (default: bindmnt)
      --install-dir DIR  Set install directory (default: $HOME/.nix-chroot)
  -h, --help             Show this help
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

need_value() {
  if [ $# -lt 2 ]; then
    echo "option '$1' requires a value" >&2
    usage >&2
    exit 2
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
  -t | --type)
    need_value "$@"
    type=$2
    shift
    ;;
  --type=*) type=${1#--type=} ;;
  --install-dir)
    need_value "$@"
    install_dir=$2
    shift
    ;;
  --install-dir=*) install_dir=${1#--install-dir=} ;;
  --)
    shift
    break
    ;;
  -?*)
    usage >&2
    exit 2
    ;;
  *)
    break
    ;;
  esac
  shift
done

dir=${1:-}

run mkdir -p "$install_dir"

if [ -z "$dir" ]; then
  echo "DIRECTORY is required" >&2
  exit 1
fi

case "$type" in
bindmnt)
  user=${USER:-}
  [ -n "$user" ] || user=$(id -un)
  run sudo mkdir -pm 0755 /nix "$dir"
  run sudo chown "$user" /nix "$dir"
  run sudo mount --bind "$dir" /nix
  ;;
nix-user-chroot)
  nix_user_chroot=$install_dir/nix-user-chroot
  if [ ! -x "$nix_user_chroot" ]; then
    run curl -Lo "$nix_user_chroot" \
      https://github.com/nix-community/nix-user-chroot/releases/download/2.1.1/nix-user-chroot-bin-2.1.1-x86_64-unknown-linux-musl
    run chmod +x "$nix_user_chroot"
  fi
  run mkdir -p "$dir"
  run "$nix_user_chroot" "$dir" bash -l
  ;;
proot)
  proot=$install_dir/proot
  if [ ! -x "$proot" ]; then
    run curl -Lo "$proot" https://proot.gitlab.io/proot/bin/proot
    run chmod +x "$proot"
  fi
  run mkdir -p "$dir"
  run "$proot" -b "$dir:/nix" bash
  ;;
*)
  printf "failed to match on type: '%s'\n" "$type"
  exit 1
  ;;
esac
