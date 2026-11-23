{
  self,
  inputs,
  lib,
  ...
}:
let
  inherit (inputs) stylix;

  theme = "catppuccin-mocha";
in
{
  modules = self.lib.eachModule (module: {
    stylix-integration = { osConfig, pkgs, ... }: {
      imports = lib.flatten [
        (lib.optional (module == "nixos") stylix.nixosModules.stylix)
        (lib.optional (module == "darwin") stylix.darwinModules.stylix)
        (lib.optional (module == "home") stylix.homeModules.stylix)
      ];

      config = lib.mergeAttrsList [
        {
          stylix = lib.mergeAttrsList [
            {
              enable = true;
              base16Scheme = "${pkgs.base16-schemes}/share/themes/${theme}.yaml";
            }
            (lib.optionalAttrs
              (lib.elem module [
                "nixos"
                "darwin"
              ])
              {
                homeManagerIntegration = {
                  autoImport = false;
                  followSystem = false;
                };
              }
            )
            (lib.optionalAttrs (module == "home") { targets.wayprompt.enable = false; })
          ];
        }
        (lib.optionalAttrs (module == "home" && osConfig != null) { nixpkgs.overlays = lib.mkForce null; })
      ];
    };
  });
}
