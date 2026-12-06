{ self, lib, ... }: {
  modules.home = self.lib.eachUser (user: {
    program-gh = {
      programs.gh = {
        enable = true;
        settings = {
          git_protocol = "ssh";
          prompt = "enabled";
        };
      };

      home.sessionVariables = lib.mergeAttrsList [
        (lib.optionalAttrs (user.ghToken != null) { GH_TOKEN = user.ghToken; })
        (lib.optionalAttrs (user.ghEnterpriseToken != null) {
          GH_ENTERPRISE_TOKEN = user.ghEnterpriseToken;
        })
      ];
    };
  });
}
