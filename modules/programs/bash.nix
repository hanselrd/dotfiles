{ self, ... }: {
  modules.home.program-bash = { config, ... }: {
    imports = [ self.modules.home.program-blesh ];

    programs.bash = {
      enable = true;
      historySize = 50000;
      historyFileSize = 100000;
      historyControl = [
        "erasedups"
        "ignoreboth"
      ];
      profileExtra = ''
        if [ -e ${config.home.homeDirectory}/.nix-profile/etc/profile.d/nix.sh ]; then
          . ${config.home.homeDirectory}/.nix-profile/etc/profile.d/nix.sh
        fi
      '';
    };

    home.sessionVariables = {
      HISTTIMEFORMAT = "${self.lib.timeFormat}  ";
    };
  };
}
