{ lib, ... }: {
  modules.home.program-blesh = { config, pkgs, ... }: {
    config = lib.mkIf config.programs.bash.enable {
      programs.bash = {
        initExtra = lib.mkMerge [
          (lib.mkOrder 50 ''
            set -- --attach=none
            . ${pkgs.blesh}/share/blesh/ble.sh
            set --
          '')
          (lib.mkOrder 2500 ''
            [ -z "''${BLE_VERSION-}" ] || ble-attach
          '')
        ];
      };

      xdg.configFile."blesh/init.sh".text = ''
        ble-bind -m emacs -f up history-substring-search-backward
        ble-bind -m emacs -f down history-substring-search-forward
      ''
      + lib.optionalString config.programs.fzf.enableBashIntegration ''
        ble-import -d integration/fzf-key-bindings
      '';
    };
  };
}
