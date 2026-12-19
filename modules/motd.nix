{ self, ... }: {
  modules.nixos = self.lib.eachUser (user: {
    motd =
      { config, pkgs, ... }:
      let
        inherit (config)
          boot
          networking
          system
          time
          ;
      in
      {
        users.motd = with config.lib.stylix.colors.withHashtag; ''
          ${pkgs.hanselrd.pastelText
            {
              fgColor = bright-blue;
              bold = true;
            }
            (
              pkgs.hanselrd.bannerText {
                font = "small";
              } "hanselrd"
            )
          }
          ${pkgs.hanselrd.pastelText
            {
              fgColor = "gray";
              bold = true;
            }
            (
              pkgs.hanselrd.bannerText {
                font = "mini";
              } networking.fqdnOrHostName
            )
          }

          ${pkgs.hanselrd.pastelText
            {
              fgColor = bright-red;
              bold = true;
            }
            ''
              UNAUTHORIZED ACCESS TO THIS DEVICE IS PROHIBITED

              You must have explicit, authorized permission to access or configure this
              device. Unauthorized attempts and actions to access or use this system may
              result in civil and/or criminal penalties. All activities performed on this
              device are logged and monitored.
            ''
          }

          ${
            pkgs.hanselrd.pastelText {
              fgColor = "gray";
              bold = true;
            } "${networking.fqdnOrHostName}"
          }: rev: ${
            pkgs.hanselrd.pastelText {
              fgColor = bright-green;
              bold = true;
            } system.configurationRevision
          } @ ${
            pkgs.hanselrd.pastelText {
              fgColor = bright-magenta;
              bold = true;
            } (pkgs.hanselrd.currentTimePretty time.timeZone)
          } by ${
            pkgs.hanselrd.pastelText {
              fgColor = bright-cyan;
              bold = true;
            } user.username
          }

          host:    ${
            pkgs.hanselrd.pastelText {
              fgColor = "gray";
              bold = true;
            } networking.fqdnOrHostName
          }
          os:      ${
            pkgs.hanselrd.pastelText {
              fgColor = bright-blue;
              bold = true;
            } "NixOS ${system.nixos.release} (${system.nixos.codeName})"
          }
          version: ${
            pkgs.hanselrd.pastelText {
              fgColor = bright-magenta;
              bold = true;
            } system.nixos.version
          }
          kernel:  ${
            pkgs.hanselrd.pastelText {
              fgColor = "gray";
              bold = true;
            } boot.kernelPackages.kernel.version
          }
          nix:     ${
            pkgs.hanselrd.pastelText {
              fgColor = bright-blue;
              bold = true;
            } pkgs.nix.version
          }
        '';
      };
  });
}
