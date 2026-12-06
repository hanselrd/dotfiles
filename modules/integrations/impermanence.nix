{ inputs, ... }:
let
  inherit (inputs) impermanence;
in
{
  modules.nixos.integration-impermanence = {
    imports = [ impermanence.nixosModules.impermanence ];
  };
}
