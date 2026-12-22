{
  self,
  inputs,
  lib,
  ...
}:
let
  nixRoot = null;
in
{
  modules = self.lib.eachModule (module: {
    common =
      { config, pkgs, ... }:
      let
        nixSourceFiles = lib.mergeAttrsList [
          (lib.mapAttrs' (
            name: value: lib.nameValuePair "nix/path/${name}" { source = value.flake; }
          ) config.nix.registry)
          (lib.mapAttrs' (
            name: value: lib.nameValuePair "nix/pin/${name}" { source = value.outPath; }
          ) self.lib.pins)
        ];
      in
      lib.mkMerge [
        {
          nix.registry =
            inputs |> lib.filterAttrs (_: lib.isType "flake") |> lib.mapAttrs (_: flake: { inherit flake; });

          nix.settings = lib.mergeAttrsList [
            {
              experimental-features = [
                "nix-command"
                "flakes"
                "pipe-operators"
              ];
              sandbox = true;
              show-trace = true;
              plugin-files = "${pkgs.nix-plugins}/lib/nix/plugins";
              extra-builtins-file = self.outPath + "/modules/lib/_builtins.nix";
            }
            (lib.optionalAttrs (nixRoot != null) {
              store = "local?store=${nixRoot}/store&state=${nixRoot}/var/nix&log=${nixRoot}/var/log/nix";
            })
            (lib.optionalAttrs (lib.elem module [
              "nixos"
              "darwin"
            ]) { auto-optimise-store = true; })
            (lib.optionalAttrs (module == "nixos") { trusted-users = [ "@wheel" ]; })
          ];

          nix.gc = lib.mergeAttrsList [
            {
              automatic = true;
              options = "--delete-older-than 7d";
            }
            (lib.optionalAttrs (lib.elem module [
              "nixos"
              "home"
            ]) { dates = "weekly"; })
            (lib.optionalAttrs (module == "darwin") {
              interval = {
                Hour = 3;
                Minute = 15;
                Weekday = 7;
              };
            })
          ];

          nix.package = lib.mkForce pkgs.nix;
        }
        (lib.optionalAttrs
          (lib.elem module [
            "nixos"
            "darwin"
          ])
          {
            nix.nixPath = [ "/etc/nix/path" ];
            environment.etc = nixSourceFiles;

            nix.optimise = lib.mergeAttrsList [
              { automatic = true; }
              (lib.optionalAttrs (module == "nixos") { dates = "weekly"; })
              (lib.optionalAttrs (module == "darwin") {
                interval = {
                  Hour = 3;
                  Minute = 15;
                  Weekday = 7;
                };
              })
            ];

            security.sudo.extraConfig = with config.lib.stylix.colors.withHashtag; ''
              Defaults pwfeedback
              Defaults insults

              Defaults passprompt="${
                pkgs.hanselrd.pastelText {
                  fgColor = bright-red;
                  bold = true;
                } "[sudo]"
              } password for ${
                pkgs.hanselrd.pastelText {
                  fgColor = bright-cyan;
                  bold = true;
                } "%p"
              }: "
            '';

            system.configurationRevision = self.shortRev or "<dirty>";
          }
        )
        (lib.optionalAttrs (module == "nixos") {
          boot.loader.efi.canTouchEfiVariables = true;

          boot.tmp.cleanOnBoot = true;

          boot.kernelPackages = pkgs.linuxPackages_latest;

          networking.firewall = {
            allowedTCPPorts = [
              5000
              9443
            ];
            allowedTCPPortRanges = [
              {
                from = 3000;
                to = 3100;
              }
            ];
          };
        })
        (lib.optionalAttrs (module == "darwin") {
          networking.computerName = config.networking.hostName;
          system.defaults.smb.NetBIOSName = config.networking.hostName;

          security.pam.services.sudo_local.touchIdAuth = true;

          system.defaults.menuExtraClock.Show24Hour = true;

          homebrew = {
            enable = true;
            onActivation = {
              autoUpdate = false;
            };
            taps = [ "homebrew/services" ];
            brews = [ ];
            casks = [ ];
          };
        })
        (lib.optionalAttrs (module == "home") {
          nix.nixPath = [ "${config.xdg.configHome}/nix/path" ];
          xdg.configFile = nixSourceFiles;

          # home.fileActivator = "putter";

          home.preferXdgDirectories = true;

          xdg.enable = true;

          # xdg.userDirs = {
          #   enable = true;
          #   createDirectories = true;
          # };

          home.shellAliases = {
            cd1 = "cd ..";
            cd2 = "cd ../..";
            cd3 = "cd ../../..";
            cd4 = "cd ../../../..";
            cd5 = "cd ../../../../..";
            rcp = "rsync -ahz --partial --info=name,progress2";
            rmv = "rsync -ahz --partial --info=name,progress2 --remove-source-files";
            rrm = "mkdir -p ${config.xdg.cacheHome}/rsync/empty && rsync -ah --partial --info=name,progress2 --delete ${config.xdg.cacheHome}/rsync/empty/";
            shroot = "sudo -E $SHELL";
            sudo = "sudo ";
            vi = "vim -u NONE -U NONE -N -i NONE";
          };

          home.sessionVariables = rec {
            BROWSER = "brave";

            CS_DISABLE_FILE_DOWNLOADS = 1;
            EDITOR = "nvim";
            SUDO_EDITOR = EDITOR;
            VISUAL = EDITOR;

            PAGER = "less -s";
            MANPAGER = PAGER;

            TERMINAL = "alacritty";

            # LD_LIBRARY_PATH = "$LD_LIBRARY_PATH\${LD_LIBRARY_PATH:+:}${pkgs.sssd}/lib";
          };
        })
      ];
  });
}
