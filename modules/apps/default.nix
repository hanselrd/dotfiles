{ self, ... }: {
  apps = self.lib.eachSystem (
    system:
    let
      pkgs = self.legacyPackages.${system};
    in
    {
      update = self.lib.mkApp (
        pkgs.writeShellApplication {
          name = "update";
          runtimeInputs = with pkgs; [ nix ];
          text = ''
            nix flake update
          '';
        }
      );

      all = self.lib.mkApp (
        pkgs.writeShellApplication {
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
