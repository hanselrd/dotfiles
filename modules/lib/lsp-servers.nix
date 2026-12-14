{
  lib.lspServers = {
    amber_lsp = {
      command = "amber-lsp";
      extensionToLanguage.".ab" = "amber";
      filetypes = [ "amber" ];
    };

    bashls = {
      command = "bash-language-server";
      args = [ "start" ];
      extensionToLanguage = {
        ".bash" = "shellscript";
        ".sh" = "shellscript";
      };
      settings.bashIde.globPattern = "*@(.sh|.inc|.bash|.command)";
    };

    basedpyright = {
      command = "basedpyright-langserver";
      args = [ "--stdio" ];
      extensionToLanguage = {
        ".py" = "python";
        ".pyi" = "python";
      };
      settings.basedpyright = {
        analysis = {
          autoSearchPaths = true;
          diagnosticMode = "openFilesOnly";
        };
        disableTaggedHints = true;
      };
    };

    clangd = {
      command = "clangd";
      args = [
        "--background-index"
        "--clang-tidy"
      ];
      extensionToLanguage = {
        ".c" = "c";
        ".cc" = "cpp";
        ".cpp" = "cpp";
        ".cu" = "cuda";
        ".cxx" = "cpp";
        ".h" = "c";
        ".hh" = "cpp";
        ".hpp" = "cpp";
        ".hxx" = "cpp";
        ".m" = "objective-c";
        ".mm" = "objective-cpp";
      };
    };

    dhall_lsp_server = {
      command = "dhall-lsp-server";
      extensionToLanguage.".dhall" = "dhall";
    };

    emmet_language_server = {
      command = "emmet-language-server";
      args = [ "--stdio" ];
    };

    emmylua_ls = {
      command = "emmylua_ls";
      extensionToLanguage.".lua" = "lua";
      settings.emmylua = {
        runtime.version = "LuaJIT";
        diagnostics.globals = [ "vim" ];
      };
    };

    expert = {
      command = "expert";
      args = [ "--stdio" ];
      extensionToLanguage = {
        ".eex" = "eelixir";
        ".ex" = "elixir";
        ".exs" = "elixir";
        ".heex" = "heex";
      };
    };

    gleam = {
      command = "gleam";
      args = [ "lsp" ];
      extensionToLanguage.".gleam" = "gleam";
    };

    gopls = {
      command = "gopls";
      extensionToLanguage.".go" = "go";
      settings.gopls = {
        semanticTokens = true;
        staticcheck = true;
      };
    };

    hls = {
      command = "haskell-language-server-wrapper";
      args = [ "--lsp" ];
      extensionToLanguage = {
        ".hs" = "haskell";
        ".lhs" = "lhaskell";
      };
      settings.haskell = {
        formattingProvider = "ormolu";
        cabalFormattingProvider = "cabal-fmt";
      };
    };

    jdtls = {
      command = "jdtls";
      extensionToLanguage.".java" = "java";
    };

    jsonls = {
      command = "vscode-json-language-server";
      args = [ "--stdio" ];
      extensionToLanguage = {
        ".json" = "json";
        ".jsonc" = "jsonc";
      };
      initializationOptions.provideFormatter = true;
    };

    kotlin_language_server = {
      command = "kotlin-language-server";
      extensionToLanguage = {
        ".kt" = "kotlin";
        ".kts" = "kotlin";
      };
    };

    nickel_ls = {
      command = "nls";
      extensionToLanguage.".ncl" = "nickel";
    };

    nil_ls = {
      command = "nil";
      extensionToLanguage.".nix" = "nix";
    };

    ocamllsp = {
      command = "ocamllsp";
      extensionToLanguage = {
        ".ml" = "ocaml";
        ".mli" = "ocaml.interface";
      };
    };

    rust_analyzer = {
      command = "rust-analyzer";
      extensionToLanguage.".rs" = "rust";
      settings."rust-analyzer".check.command = "clippy";
    };

    templ = {
      command = "templ";
      args = [ "lsp" ];
      extensionToLanguage.".templ" = "templ";
    };

    tsc = {
      command = "tsc";
      args = [
        "--lsp"
        "--stdio"
      ];
      extensionToLanguage = {
        ".cjs" = "javascript";
        ".cts" = "typescript";
        ".js" = "javascript";
        ".jsx" = "javascriptreact";
        ".mjs" = "javascript";
        ".mts" = "typescript";
        ".ts" = "typescript";
        ".tsx" = "typescriptreact";
      };
    };

    zls = {
      command = "zls";
      extensionToLanguage = {
        ".zig" = "zig";
        ".zon" = "zig";
      };
    };
  };
}
