{ self, lib, ... }: {
  modules.home.program-gdb = { config, pkgs, ... }: {
    home.packages = with pkgs; [ gdb ];

    xdg.configFile."gdb/gdbearlyinit".text = ''
      set startup-quietly on
    '';

    xdg.configFile."gdb/gdbinit" = {
      text = with config.lib.stylix.colors.withHashtag; ''
        set disassembly-flavor intel
        set disassemble-next-line auto
        set history save on
        set history size 10000
        set history remove-duplicates unlimited
        set history filename ${config.home.homeDirectory}/.gdb_history
        set print pretty on
        set print object on
        set print static-members on
        set print vtbl on
        set print demangle on
        set print asm-demangle on
        set pagination off
        set confirm off

        set style filename foreground ${green}
        set style function foreground ${yellow}
        set style variable foreground ${cyan}
        set style address foreground ${blue}
        set style highlight foreground ${bright-red}
        set style line-number foreground ${base03}
        set style metadata foreground ${base03}
        set style disassembler mnemonic foreground ${magenta}
        set style disassembler register foreground ${red}
        set style disassembler immediate foreground ${blue}
        set style disassembler address foreground ${blue}
        set style disassembler symbol foreground ${yellow}
        set style disassembler comment foreground ${base03}
        set style tui-border foreground ${base03}
        set style tui-active-border foreground ${bright-red}

        set prompt ${
          lib.replaceStrings [ "\\033" "m" ] [ "\\001\\033" "m\\002" ] (
            self.lib.pastelText {
              inherit pkgs;
              fgColor = bright-red;
              bold = true;
              escapeStyle = "octal";
            } "(gdb) "
          )
        }
      '';
    };
  };
}
