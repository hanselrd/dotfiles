{ self, ... }:
{
  packages = self.lib.eachSystem (
    system:
    let
      pkgs = self.legacyPackages.${system};
    in
    rec {
      dotfiles = pkgs.buildGoModule {
        name = "dotfiles";
        src = self.outPath;
        vendorHash = "sha256-V+hfMkCeVDSOfVgK8hWxlSXEclavKKOeKEHeshLwTrs=";
        subPackages = [ "cmd/..." ];
        env.CGO_ENABLED = "0";
        goSum = self.outPath + "/go.sum";
        ldflags = [
          "-s"
          "-w"
          "-X github.com/hanselrd/dotfiles/internal/build.Version=${self.shortRev or self.dirtyShortRev or "dev"}"
        ];
      };

      dotfiles-with-secrets =
        if builtins.readFile ../../secrets/go.mod != "" then
          dotfiles.overrideAttrs {
            name = "dotfiles-with-secrets";
            vendorHash = "sha256-btdANVeR3DoFh5nIwLYyH+/a6IHJ5vRPfgFF27mgaY8=";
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
