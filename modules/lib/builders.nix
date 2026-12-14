{
  self,
  inputs,
  lib,
  ...
}:
let
  inherit (inputs) nixpkgs home-manager nix-darwin;
in
{
  lib = rec {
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

    mkApp' = drv: exeName: {
      type = "app";
      program = lib.getExe' drv exeName;
      meta.description = exeName;
    };

    mkApp = drv: mkApp' drv drv.meta.mainProgram;
  };
}
