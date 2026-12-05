{ self, lib, ... }:
let
  rules = import (self.outPath + "/secrets/agenix-rules.nix");

  prelude = ''
    yes=0
    args=()
    while [ "$#" -gt 0 ]; do
      case $1 in
        -y|--yes) yes=1 ;;
        -h|--help)
          echo "usage: $cmd [-y|--yes] [file...]"
          exit 0
          ;;
        -*)
          echo "$cmd: unknown option: $1" >&2
          exit 2
          ;;
        *) args+=("$1") ;;
      esac
      shift
    done

    orig=$PWD
    root=$(git rev-parse --show-toplevel)
    cd "$root/secrets"

    all=(${lib.escapeShellArgs (lib.map (lib.removeSuffix ".age") (lib.attrNames rules))})
    declare -A known=()
    for c in "''${all[@]}"; do known[$c]=1; done

    targets=()
    if [ "''${#args[@]}" -eq 0 ]; then
      targets=("''${all[@]}")
    else
      for a in "''${args[@]}"; do
        case $a in
          /*) p=$a ;;
          *) p=$orig/$a ;;
        esac
        c=$(realpath -m --relative-to="$PWD" -- "$p")
        c=''${c%.age}
        if [ -z "''${known[$c]:-}" ] && [ -n "''${known[''${a%.age}]:-}" ]; then c=''${a%.age}; fi
        if [ -z "''${known[$c]:-}" ]; then
          echo "$cmd: not a managed secret: $a" >&2
          exit 1
        fi
        targets+=("$c")
      done
    fi

    tmp=$(mktemp -d)
    trap 'rm -rf "$tmp"' EXIT

    report() { printf '%-9s %s\n' "$1" "$2"; }

    show_diff() {
      env -C "$tmp" git diff --no-index --src-prefix= --dst-prefix= "$1" "$2" || true
    }

    confirm() {
      if [ "$yes" -eq 1 ]; then return 0; fi
      if [ ! -t 0 ]; then
        echo "$cmd: not interactive, pass --yes" >&2
        exit 1
      fi
      read -r -p "$1 [y/N] " ans
      case $ans in
        [yY]|[yY][eE][sS]) ;;
        *)
          echo "aborted" >&2
          exit 1
          ;;
      esac
    }

    declare -A state=() stale=()

    if [ "$mode" = encrypt ]; then
      while IFS= read -r line; do
        c=''${line#✗ }
        stale[''${c%.age}]=1
      done < <(agenix -c 2>/dev/null | grep '^✗ ' || true)
    fi

    for c in "''${targets[@]}"; do
      for d in dec age plain; do mkdir -p "$tmp/$d/$(dirname "$c")"; done
      if [ ! -f "$c.age" ]; then
        if [ -s "$c" ]; then state[$c]=new; else state[$c]=absent; fi
      elif ! agenix -d "$c.age" > "$tmp/dec/$c" 2>/dev/null; then
        state[$c]=nokey
      elif [ ! -s "$c" ]; then
        state[$c]=undecrypted
      elif cmp -s "$tmp/dec/$c" "$c"; then
        state[$c]=same
      else
        state[$c]=changed
        cat "$tmp/dec/$c" > "$tmp/age/$c"
        cat "$c" > "$tmp/plain/$c"
      fi
    done

    todo=()
    changed=0
    for c in "''${targets[@]}"; do
      case $mode:''${state[$c]}:''${stale[$c]:-0} in
        encrypt:same:1|encrypt:undecrypted:1)
          report rekey "$c (recipients changed)"
          todo+=("$c")
          ;;
        *:same:*|*:absent:*) ;;
        *:nokey:*) report skipped "$c (cannot decrypt)" ;;
        *:changed:*)
          report changed "$c"
          todo+=("$c")
          changed=1
          ;;
        decrypt:new:*) report skipped "$c (no .age yet)" ;;
        *:new:*)
          report new "$c"
          todo+=("$c")
          ;;
        decrypt:undecrypted:*)
          report restore "$c"
          todo+=("$c")
          ;;
        *:undecrypted:*) report skipped "$c (not decrypted)" ;;
        *) ;;
      esac
    done

    if [ "''${#todo[@]}" -eq 0 ]; then
      echo "up to date"
      exit 0
    fi

    if [ "$changed" -eq 1 ]; then show_diff "$old" "$new"; fi
  '';

  mkSecretsApp =
    pkgs:
    {
      name,
      mode,
      old,
      new,
      apply,
    }:
    self.lib.mkApp (
      pkgs.writeShellApplication {
        inherit name;
        runtimeInputs = with pkgs; [
          agenix
          git
          gnugrep
        ];
        text = ''
          cmd='${name}'
          mode='${mode}'
          old='${old}'
          new='${new}'
          ${prelude}
          ${apply}
        '';
      }
    );
in
{
  apps = self.lib.eachSystem (
    system:
    let
      pkgs = self.legacyPackages.${system};
    in
    {
      diff-secrets = mkSecretsApp pkgs {
        name = "diff-secrets";
        mode = "diff";
        old = "age";
        new = "plain";
        apply = "";
      };

      encrypt-secrets = mkSecretsApp pkgs {
        name = "encrypt-secrets";
        mode = "encrypt";
        old = "age";
        new = "plain";
        apply = ''
          confirm "Encrypt ''${#todo[@]} file(s)?"
          for c in "''${todo[@]}"; do
            src=$c
            if [ ! -s "$c" ]; then src=$tmp/dec/$c; fi
            agenix -e "$c.age" < "$src"
            report encrypted "$c"
          done
        '';
      };

      decrypt-secrets = mkSecretsApp pkgs {
        name = "decrypt-secrets";
        mode = "decrypt";
        old = "plain";
        new = "age";
        apply = ''
          confirm "Decrypt ''${#todo[@]} file(s)?"
          for c in "''${todo[@]}"; do
            cat "$tmp/dec/$c" > "$c"
            report decrypted "$c"
          done
        '';
      };
    }
  );
}
