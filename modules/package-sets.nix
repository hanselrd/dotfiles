{ self, lib, ... }: {
  modules = self.lib.eachModule (
    module:
    lib.mapAttrs' (
      name: packageSet:
      lib.nameValuePair "package-set-${name}" (
        { pkgs, ... }:
        let
          packages = packageSet pkgs |> lib.filter (lib.meta.availableOn pkgs.stdenv.hostPlatform);
        in
        lib.mergeAttrsList [
          (lib.optionalAttrs (lib.elem module [
            "nixos"
            "darwin"
          ]) { environment.systemPackages = packages; })
          (lib.optionalAttrs (module == "home") { home.packages = packages; })
        ]
      )
    ) self.lib.packageSets
  );
}
