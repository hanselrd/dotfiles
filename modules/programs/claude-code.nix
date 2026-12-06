{ self, lib, ... }: {
  modules.home.program-claude-code =
    { config, pkgs, ... }:
    let
      claude-plugins-official = pkgs.fetchFromGitHub {
        owner = "anthropics";
        repo = "claude-plugins-official";
        rev = "098f248576bd9ef0b8da1a5c70c390ea9efa9023"; # github:anthropics/claude-plugins-official/main
        hash = "sha256-o9c0iy65DfSLsI72Z0r+yOL5viI2Rpwtd0Xihnl+fQM=";
      };
    in
    {
      programs.claude-code = {
        enable = true;
        configDir = "${config.xdg.configHome}/claude";
        plugins = {
          # security-guidance = "${claude-plugins-official}/plugins/security-guidance";
          claude-md-management = "${claude-plugins-official}/plugins/claude-md-management";
          code-review = "${claude-plugins-official}/plugins/code-review";
          code-simplifier = "${claude-plugins-official}/plugins/code-simplifier";
          feature-dev = "${claude-plugins-official}/plugins/feature-dev";
          frontend-design = "${claude-plugins-official}/plugins/frontend-design";
          skill-creator = "${claude-plugins-official}/plugins/skill-creator";
          superpowers = pkgs.fetchFromGitHub {
            owner = "obra";
            repo = "superpowers";
            rev = "22f0b463e7a5e579904dd6211a520321035526f7"; # github:obra/superpowers/main
            hash = "sha256-rP5YsyGuPd9YSW/Fj3aukrq1bLuV+nwwQMK4JaZQgkI=";
          };
        };
        settings = {
          env = {
            CLAUDE_CODE_DISABLE_NONESSENTIAL_TRAFFIC = "1";
            CLAUDE_CODE_EXPERIMENTAL_AGENT_TEAMS = "1";
          };
          model = "opusplan";
          theme = "dark";
        };
      };

      home.sessionVariables = {
        CLAUDE_CODE_OAUTH_TOKEN = lib.fileContents (self.outPath + "/secrets/claude-code-oauth-token");
      };
    };
}
