{
  modules.home.development-javascript = { pkgs, ... }: {
    home.packages = with pkgs; [
      bun
      nodejs
      typescript
      vscode-json-languageserver
    ];

    home.sessionVariables = {
      NEXT_TELEMETRY_DISABLED = 1;
    };
  };
}
