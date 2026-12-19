{ lib, pkgs }:
let
  goTest = pkgs.hanselrd.writePosixShellApplication {
    name = "go-test";
    runtimeInputs = with pkgs; [ go ];
    runtimeEnv.CGO_ENABLED = "0";
    text = ''
      [ -s "$1/go.mod" ] || exit 0
      cd "$1"
      go test ./...
    '';
  };

  goFiles = "\\.(go|mod|sum)(\\.age)?$";
in
{
  go-test = {
    enable = true;
    name = "go test";
    entry = "${lib.getExe goTest} .";
    files = goFiles;
    pass_filenames = false;
    stages = [ "pre-commit" ];
  };

  go-test-secrets = {
    enable = true;
    name = "go test (secrets)";
    entry = "${lib.getExe goTest} secrets";
    files = goFiles;
    pass_filenames = false;
    stages = [ "pre-commit" ];
  };

  nix-flake-check = {
    enable = true;
    name = "nix flake check";
    entry = "nix flake check --impure";
    always_run = true;
    pass_filenames = false;
    stages = [ "pre-push" ];
  };
}
