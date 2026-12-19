{ self, lib, ... }: {
  modules.home = self.lib.eachUser (user: {
    program-neovim = { config, pkgs, ... }: {
      programs.neovim = {
        enable = true;
        plugins = with pkgs.vimPlugins; [
          git-blame-nvim
          # mini-nvim
          (mini-nvim.overrideAttrs {
            version = self.lib.pins.mini-nvim.rev;
            src = self.lib.pins.mini-nvim.outPath;
          })
          nvim-lspconfig
          nvim-treesitter-context
          nvim-treesitter.withAllGrammars
          plenary-nvim
          rainbow-delimiters-nvim
          telescope-fzf-native-nvim
          telescope-nvim
          vim-abolish
          vim-eunuch
          vim-textobj-entire
          (pkgs.vimUtils.buildVimPlugin {
            pname = "amber-vim";
            version = self.lib.pins.amber-vim.rev;
            src = self.lib.pins.amber-vim.outPath;
          })
        ];
        extraPackages = with pkgs; [ emmet-language-server ];
        viAlias = true;
        vimAlias = true;
        vimdiffAlias = true;
        withNodeJs = true;
        initLua =
          pkgs.replaceVars ./config.lua {
            inherit (self.lib) timeFormat;
            inherit (user) name;
            inherit (config.home) username;
            inherit (config.xdg) cacheHome;
            lspServers = lib.toJSON self.lib.lspServers;
          }
          |> lib.readFile;
      };
    };
  });
}
