{ self, inputs, ... }:
let
  inherit (inputs) nixpkgs home-manager nix-darwin;
in
{
  lib = {
    mkNixosConfiguration =
      module:
      nixpkgs.lib.nixosSystem {
        modules = [
          # nixpkgs.nixosModules.readOnlyPkgs
          ({ config, ... }: { nixpkgs.pkgs = self.legacyPackages.${config.nixpkgs.hostPlatform.system}; })
          module
        ];
      };

    mkDarwinConfiguration =
      module:
      nix-darwin.lib.darwinSystem {
        modules = [
          ({ config, ... }: { nixpkgs.pkgs = self.legacyPackages.${config.nixpkgs.hostPlatform.system}; })
          module
        ];
      };

    mkHomeConfiguration =
      system: module:
      home-manager.lib.homeManagerConfiguration {
        pkgs = self.legacyPackages.${system};
        modules = [ module ];
        extraSpecialArgs = {
          osConfig = null;
        };
      };
  };
}
