{ exec, ... }:
let
  shellHelpers = ''
    escape() { printf '%s' "$1" | sed 's/[\\"$]/\\&/g'; }
    fail() {
      printf 'builtins.throw "%s"' "$(escape "$1")"
      exit 0
    }
    require() {
      missing=
      for name; do
        command -v "$name" > /dev/null 2>&1 || missing="''${missing:+$missing, }$name"
      done
      [ -z "$missing" ] || {
        printf '%s' "$missing"
        exit 127
      }
    }
    isNumber() {
      command -v jq > /dev/null 2>&1 || fail "Command not found: jq"
      printf '%s' "$1" | jq -e 'type == "number"' > /dev/null 2>&1
    }

    toInt() {
      case "$1" in *[.eE]*) fail "Output is not an integer: $1" ;; esac
      isNumber "$1" || fail "Output is not an integer: $1"
      printf '%s' "$1"
    }
    toFloat() {
      isNumber "$1" || fail "Output is not a number: $1"
      printf '(builtins.fromJSON "%s" + 0.0)' "$1"
    }
    toBool() {
      case "$1" in
      true | false) printf '%s' "$1" ;;
      *) fail "Output is not a boolean: $1" ;;
      esac
    }
    toString() { printf '"%s"' "$(escape "$1")"; }
    toPath() {
      case "$1" in
      /*) printf '(/. + "%s")' "$(escape "$1")" ;;
      *) fail "Output is not an absolute path: $1" ;;
      esac
    }
    toNull() { printf 'null'; }
    toJson() { printf 'builtins.fromJSON "%s"' "$(escape "$1")"; }
  '';

  converters = {
    int = "toInt";
    float = "toFloat";
    bool = "toBool";
    string = "toString";
    path = "toPath";
    null = "toNull";
    json = "toJson";
  };

  run = builtins.mapAttrs (
    _: converter: script: args:
    exec (
      [
        "sh"
        "-c"
        ''
          set -eu
          ${shellHelpers}
          main() {
            require sed
            ${script}
          }
          set +e
          output=$(
            set -e
            main "$@"
          )
          status=$?
          set -e
          case "$status" in
          0) ;;
          127)
            printf 'builtins.throw "Command not found%s"' "''${output:+: $output}"
            exit 0
            ;;
          *) fail "Script failed with exit status $status" ;;
          esac
          ${converter} "$output"
        ''
        "sh"
      ]
      ++ builtins.map builtins.toString args
    )
  ) converters;

  isAbsolute = p: builtins.isPath p || builtins.isString p && builtins.substring 0 1 p == "/";

  checkSecretArgs =
    name: identity: secret:
    (isAbsolute identity || builtins.throw "${name}: identity must be an absolute path")
    && (
      builtins.isPath secret
      || builtins.throw "${name}: give the secret as a Nix path, not a string, to keep evaluation pure"
    );
in
{
  getRandomString =
    length:
    assert
      builtins.isInt length && length > 0
      || builtins.throw "getRandomString: length must be a positive integer";
    run.string ''
      LC_ALL=C tr -dc 'a-z0-9' < /dev/urandom | head -c "$1"
    '' [ length ];

  getDevicePartition =
    file:
    assert isAbsolute file || builtins.throw "getDevicePartition: file must be an absolute path";
    run.string ''
      require findmnt
      findmnt -nvo source -T "$1"
    '' [ file ];

  getDevice =
    file:
    assert isAbsolute file || builtins.throw "getDevice: file must be an absolute path";
    run.string ''
      require findmnt lsblk
      partition=$(findmnt -nvo source -T "$1")
      lsblk -dpno pkname "$partition"
    '' [ file ];

  decryptSecretContents =
    identity: secret:
    assert checkSecretArgs "decryptSecretContents" identity secret;
    run.string
      ''
        require age
        age -d -i "$1" "$2"
      ''
      [
        identity
        secret
      ];

  decryptSecret =
    identity: secret:
    assert checkSecretArgs "decryptSecret" identity secret;
    run.path
      ''
        require age
        umask 077
        dir=$(mktemp -d "''${XDG_RUNTIME_DIR:-''${TMPDIR:-/tmp}}/decrypt-secret.XXXXXX")
        age -d -i "$1" -o "$dir/secret" "$2"
        printf '%s' "$dir/secret"
      ''
      [
        identity
        secret
      ];
}
