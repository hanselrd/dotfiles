{ self, ... }: {
  modules.home.program-lldb = { config, pkgs, ... }: {
    home.packages = with pkgs; [ lldb ];

    home.file.".lldbinit" = {
      text = with config.lib.stylix.colors.withHashtag; ''
        settings set target.x86-disassembly-flavor intel
        settings set auto-confirm true
        settings set interpreter.prompt-on-quit false
        settings set show-autosuggestion true

        settings set prompt-ansi-prefix ""
        settings set prompt-ansi-suffix ""
        settings set prompt ${
          self.lib.pastelText {
            inherit pkgs;
            fgColor = bright-red;
            bold = true;
            escapeStyle = "hex";
          } "(lldb) "
        }
      '';
    };
  };
}
