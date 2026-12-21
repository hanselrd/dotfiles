{ self, lib, ... }:
let
  inherit (self.lib.pins) anthropic-skills claude-plugins-official jezweb-skills;
in
{
  modules.home.program-claude-code = { config, ... }: {
    programs.claude-code = {
      enable = true;
      configDir = "${config.xdg.configHome}/claude";
      plugins = lib.mergeAttrsList [
        (lib.genAttrs [
          "champion-kit"
          "claude-code-setup"
          "claude-md-management"
          "code-modernization"
          "code-review"
          "code-simplifier"
          "commit-commands"
          "explanatory-output-style"
          "feature-dev"
          "frontend-design"
          "hookify"
          "learning-output-style"
          "mcp-server-dev"
          "plugin-dev"
          "pr-review-toolkit"
          "security-guidance"
          "skill-creator"
        ] (name: claude-plugins-official.outPath + "/plugins/${name}"))
        (lib.genAttrs [ "design-assets" "frontend" "web-design" "writing" ] (
          name: jezweb-skills.outPath + "/plugins/${name}"
        ))
        (lib.genAttrs [ "andrej-karpathy-skills" "cc-skills-golang" "mattpocock-skills" "superpowers" ] (
          name: self.lib.pins.${name}.outPath
        ))
      ];
      skills = lib.mergeAttrsList [
        (lib.genAttrs [ "debrief" ] (name: ./skills/${name}))
        (lib.genAttrs [
          "academy-guide"
          "algorithmic-art"
          "canvas-design"
          "discernment-nudge"
          "doc-coauthoring"
          "docx"
          "internal-comms"
          "pdf"
          "pptx"
          "slack-gif-creator"
          "theme-factory"
          "xlsx"
        ] (name: anthropic-skills.outPath + "/skills/${name}"))
        (lib.genAttrs [ "asd-ste100" "humanizer" ] (name: self.lib.pins.${name}.outPath))
      ];
      lspServers =
        self.lib.lspServers
        |> lib.filterAttrs (_: lspServer: lspServer ? extensionToLanguage)
        |> lib.mapAttrs (_: lspServer: lib.removeAttrs lspServer [ "filetypes" ]);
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
