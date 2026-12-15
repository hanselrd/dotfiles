{ self,lib, ... }: {
  packages = self.lib.eachSystem (
    system:
    let
      pkgs = self.legacyPackages.${system};
    in
    rec {
      dotfiles = pkgs.buildGoModule {
        name = "dotfiles";
        src = self.outPath;
        vendorHash = "sha256-PBDfi6qvN9o+xsaqwXUVOTnIYzC13tF9NMDHDfVtIco=";
        subPackages = [ "cmd/..." ];
        env.CGO_ENABLED = "0";
        goSum = self.outPath + "/go.sum";
        ldflags = [
          "-s"
          "-w"
          "-X github.com/hanselrd/dotfiles/internal/build.Version=${
            self.shortRev or self.dirtyShortRev or "unknown"
          }"
        ];
      };

      dotfiles-with-secrets =
        if lib.readFile (self.outPath + "/secrets/go.mod" ) != "" then
          dotfiles.overrideAttrs {
            name = "dotfiles-with-secrets";
            vendorHash = "sha256-xT9VLL1OnvUgYjYasjODkUslJl0P7chjsonb30YOnrc=";
            proxyVendor = true;
            modRoot = "secrets";
            goSum = self.outPath + "/secrets/go.sum";
            postInstall = ''
              ln -s ${dotfiles}/bin/* $out/bin
            '';
          }
        else
          dotfiles;
    }
  );
}
