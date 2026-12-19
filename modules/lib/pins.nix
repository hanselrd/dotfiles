let
  mkGitHubPin =
    {
      owner,
      repo,
      rev,
      hash,
    }:
    builtins.fetchTree {
      type = "github";
      inherit owner repo rev;
      narHash = hash;
    };
in
{
  lib.pins = {
    amber-vim = mkGitHubPin {
      owner = "amber-lang";
      repo = "amber-vim";
      rev = "0cd0acda4e3d168ac7a3d1a8fa6a361e37bbb6bc"; # github:amber-lang/amber-vim/main
      hash = "sha256-eQV2YUs7brdSC1g4tsm4pRlXQaqZl8d4BJEi3xBR3kI=";
    };

    andrej-karpathy-skills = mkGitHubPin {
      owner = "forrestchang";
      repo = "andrej-karpathy-skills";
      rev = "2c606141936f1eeef17fa3043a72095b4765b9c2"; # github:forrestchang/andrej-karpathy-skills/main
      hash = "sha256-4z/wRdYH7UXRzF8RJU0sw8xbpx0BW/7CBv5sVEC2knY=";
    };

    anthropic-skills = mkGitHubPin {
      owner = "anthropics";
      repo = "skills";
      rev = "c82f95bc9d46711013adb11f692bcd915f559ce0"; # github:anthropics/skills/main
      hash = "sha256-nRGOpLtU+chTbXIm5j9nKTLWFhGz4I16NF3f0GAZibU=";
    };

    asd-ste100 = mkGitHubPin {
      owner = "danyuchn";
      repo = "asd-ste100-skill";
      rev = "3ff5599c02129656008d3775dbbb53dba60873f8"; # github:danyuchn/asd-ste100-skill/master
      hash = "sha256-xUohwk+tf5jZzgi6RKG8/NhC5aKJn3EEqAnHSO9wYAk=";
    };

    cc-skills-golang = mkGitHubPin {
      owner = "samber";
      repo = "cc-skills-golang";
      rev = "545e9d9aaf00df6a5ac8ff6c7bb3f977a6621bbf"; # github:samber/cc-skills-golang/main
      hash = "sha256-TN8QHFraNOhy33ukIRl1dWDl9b1wZrPES0UG0gV9nc0=";
    };

    claude-plugins-official = mkGitHubPin {
      owner = "anthropics";
      repo = "claude-plugins-official";
      rev = "c9308d8f85c0dd11919e9c9620743e5246980241"; # github:anthropics/claude-plugins-official/main
      hash = "sha256-URuxIAZKCaFV7MkCvO2aEQgp2JZGwfwFx2S6+on+L1Y=";
    };

    humanizer = mkGitHubPin {
      owner = "blader";
      repo = "humanizer";
      rev = "a7d8ee075f06e624024beac0d4485b179a5e16ab"; # github:blader/humanizer/main
      hash = "sha256-68wIor6AOHc5s49HX4872VFlnTpNkgplGIlDMzSQqjg=";
    };

    jezweb-skills = mkGitHubPin {
      owner = "jezweb";
      repo = "claude-skills";
      rev = "1260fa7439b36b18dbf16648ccc7fb44783f6c23"; # github:jezweb/claude-skills/main
      hash = "sha256-wCu8G1YR6jXIpCpQs+Y/OcOuMd3vql83NHd/VkOJoY4=";
    };

    mattpocock-skills = mkGitHubPin {
      owner = "mattpocock";
      repo = "skills";
      rev = "349eb107553f051004ac8fb48323ba4e0e804193"; # github:mattpocock/skills/main
      hash = "sha256-AdSZJFKVA7LC1TxjZKWIi0aZ9W40ix2ASPqNGZmC5XM=";
    };

    mini-nvim = mkGitHubPin {
      owner = "nvim-mini";
      repo = "mini.nvim";
      rev = "80d2d163b8bb585a60ff580e86eb5b30ada162de"; # github:nvim-mini/mini.nvim/v0.19.0
      hash = "sha256-gNo7kIfRKtPPrehBPpp+7AV4pojbH+CgcQ0o400aEHk=";
    };

    superpowers = mkGitHubPin {
      owner = "obra";
      repo = "superpowers";
      rev = "522986dabe61efd8bee711a6ffe30df679cf6195"; # github:obra/superpowers/main
      hash = "sha256-uAzQlxQtuWLyT1XQqm/NOSzkT5TXpQgWLH+tUWMiXSM=";
    };

    tmux-current-pane-hostname = mkGitHubPin {
      owner = "soyuka";
      repo = "tmux-current-pane-hostname";
      rev = "0a8a187afcdf258e32a6b014105c12d344b670a5"; # github:soyuka/tmux-current-pane-hostname/master
      hash = "sha256-t5jRUvwiwym6f7vfKD/D0Vu1UXpxRMCLNyBbY0nZciw=";
    };

    tmux-mode-indicator = mkGitHubPin {
      owner = "MunifTanjim";
      repo = "tmux-mode-indicator";
      rev = "7027903adca37c54cb8f5fa99fc113b11c23c2c4"; # github:MunifTanjim/tmux-mode-indicator/master
      hash = "sha256-SAzsn4LoG8Ju5t13/U3/ctlJQPyPgv2FjpPkWSeKbP0=";
    };

    tmux-online-status = mkGitHubPin {
      owner = "tmux-plugins";
      repo = "tmux-online-status";
      rev = "82f4fbcaee7ece775f37cf7ed201f9d4beab76b8"; # github:tmux-plugins/tmux-online-status/master
      hash = "sha256-vsR/OfcXK2YL4VmdVku3XxGbR5exgnbmlPVIQ2LnWBg=";
    };
  };
}
