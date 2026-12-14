{ exec, ... }:
let
  prelude = ''
    nix_die() { echo "$1" >&2; exit 1; }
    nix_escape() {
      printf '%s' "$1" | sed -e 's/\\/\\\\/g' -e 's/"/\\"/g' -e 's/\$/\\$/g'
    }
    nix_matches() { printf '%s' "$1" | grep -Eqx -- "$2"; }

    nix_int() {
      nix_matches "$1" '-?[0-9]+' || nix_die "nix_int: not an int: $1"
      printf '%s' "$1"
    }
    nix_float() {
      nix_matches "$1" '-?[0-9]+(\.[0-9]+)?([eE][-+]?[0-9]+)?' \
        || nix_die "nix_float: not a float: $1"
      case "$1" in *.*|*[eE]*) printf '%s' "$1" ;; *) printf '%s.0' "$1" ;; esac
    }
    nix_bool() {
      case "$1" in
        true|false) printf '%s' "$1" ;;
        *) nix_die "nix_bool: not a bool: $1" ;;
      esac
    }
    nix_string() { printf '"%s"' "$(nix_escape "$1")"; }
    nix_path() {
      case "$1" in
        /*) printf '(/. + "%s")' "$(nix_escape "$1")" ;;
        *) nix_die "nix_path: not an absolute path: $1" ;;
      esac
    }
    nix_null() { printf 'null'; }
    nix_json() { printf 'builtins.fromJSON "%s"' "$(nix_escape "$1")"; }
  '';

  run =
    type: script: args:
    exec (
      [
        "sh"
        "-c"
        ''
          set -eu
          ${prelude}
          main() {
          ${script}
          }
          out="$(main "$@")"
          nix_${type} "$out"
        ''
        "sh"
      ]
      ++ builtins.map builtins.toString args
    );

  as = builtins.listToAttrs (
    builtins.map
      (type: {
        name = type;
        value = run type;
      })
      [
        "int"
        "float"
        "bool"
        "string"
        "path"
        "null"
        "json"
      ]
  );

  assertMsg = pred: msg: pred || builtins.throw msg;
in
{
  getRandomString =
    length:
    as.string ''
      LC_ALL=C tr -dc 'a-z0-9' </dev/urandom | head -c "$1"
    '' [ length ];

  getDevicePartition = file: as.string ''findmnt -no source -T "$1"'' [ file ];

  getDevice =
    file:
    as.string ''
      lsblk -dpno pkname "$(findmnt -no source -T "$1")"
    '' [ file ];

  decryptSecret =
    identity: secret:
    assert assertMsg (builtins.isPath secret)
      "The file to decrypt must be given as a path to prevent impurity";
    as.path
      ''
        out="$(mktemp -p "''${XDG_RUNTIME_DIR:-/tmp}" decrypt-secret.XXXXXX)"
        age -d -i "$1" -o "$out" "$2"
        printf '%s' "$out"
      ''
      [
        identity
        secret
      ];
}
