{
  self,
  inputs,
  lib,
  ...
}:
let
  inherit (inputs) git-hooks;
in
{
  devShells = self.lib.eachSystem (
    system:
    let
      pkgs = self.legacyPackages.${system};
      gitHooks = git-hooks.lib.${system}.run {
        src = self.outPath;
        hooks = import ./_git-hooks.nix { inherit lib pkgs; };
      };
    in
    {
      default = pkgs.mkShellNoCC {
        packages =
          with pkgs;
          [
            age
            coreutils
            git
            gnused
            home-manager
            jq
            nh
            nix
            nix-plugins
          ]
          ++ gitHooks.enabledPackages;
        NH_FLAKE = self.outPath;
        shellHook = ''
          . ${self.outPath + "/scripts/nix-config.sh"}
          export NIX_CONFIG=$(
            cat << EOF
          $NIX_CONFIG
          plugin-files = ${pkgs.nix-plugins}/lib/nix/plugins
          extra-builtins-file = ${self.outPath + "/modules/lib/_builtins.nix"}
          EOF
          )
          ${gitHooks.shellHook}
          nix --version
        '';
      };
    }
  );
}
