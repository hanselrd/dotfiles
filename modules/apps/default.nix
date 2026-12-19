{ self, ... }: {
  apps = self.lib.eachSystem (
    system:
    let
      pkgs = self.legacyPackages.${system};
      dotfiles = self.packages.${system}.dotfiles;
    in
    {
      update = self.lib.mkApp (
        pkgs.hanselrd.writePosixShellApplication {
          name = "update";
          runtimeInputs = with pkgs; [
            go
            nix
          ];
          runtimeEnv.CGO_ENABLED = "0";
          text = ''
            [ -f flake.nix ] || {
              echo "update: run this from the repository root" >&2
              exit 1
            }
            nix flake update
            for module in . secrets; do
              [ -s "$module/go.mod" ] || continue
              (
                cd "$module"
                go get -u -t ./...
                go mod tidy
              )
            done
            go run ./cmd/update "$@"
          '';
        }
      );

      secrets = self.lib.mkApp' dotfiles "secrets";

      eject = self.lib.mkApp' dotfiles "eject";

      all = self.lib.mkApp (
        pkgs.hanselrd.writePosixShellApplication {
          name = "all";
          runtimeInputs = with pkgs; [ nix ];
          text = ''
            nix fmt
            nix run .#update
          '';
        }
      );
    }
  );
}
