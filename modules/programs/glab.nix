{ self, lib, ... }: {
  modules.home = self.lib.eachUser (user: {
    glab-program = { pkgs, ... }: {
      home.packages = with pkgs; [ glab ];

      xdg.configFile."glab-cli/config.yml".source = (pkgs.formats.yaml { }).generate "glab-config.yml" {
        git_protocol = "ssh";
        check_update = false;
        display_hyperlinks = true;
      };

      home.sessionVariables = lib.optionalAttrs (user.glabToken != null) {
        GITLAB_TOKEN = user.glabToken;
      };
    };
  });
}
