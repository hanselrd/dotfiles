{ inputs, ... }:
let
  inherit (inputs) disko;
in
{
  modules.nixos.integration-disko = {
    imports = [ disko.nixosModules.disko ];
  };
}
