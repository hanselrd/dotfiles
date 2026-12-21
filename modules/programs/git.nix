{ self, lib, ... }: {
  modules.home = self.lib.eachUser (user: {
    program-git =
      { pkgs, ... }:
      let
        coreutils = lib.getExe' pkgs.coreutils;
        git = lib.getExe pkgs.git;
      in
      {
        programs.git = {
          enable = true;
          lfs.enable = true;
          settings = {
            user = { inherit (user) name email; };
            log.date = "format-local:${self.lib.timeFormat}";
            commit.verbose = true;
            diff = {
              algorithm = "histogram";
              colorMoved = "default";
              mnemonicPrefix = true;
            };
            feature.manyFiles = true;
            grep.lineNumber = true;
            push.autoSetupRemote = true;
            init.defaultBranch = lib.mkForce "master";
            merge.conflictStyle = "zdiff3";
            safe.directory = "*";
            # status.showUntrackedFiles = "no";
            # core = {
            #   checkStat = "minimal";
            #   trustctime = false;
            # };
            filter = {
              secrets = {
                smudge = coreutils "cat";
                clean = "${coreutils "printf"} ''";
                required = true;
              };
            };
            alias = {
              bclone = ''
                !f() {
                  set -e
                  d=$(${coreutils "basename"} "$1" .git)
                  ${git} clone --bare "$1" "$d/.git"
                  ${git} -C "$d" config remote.origin.fetch '+refs/heads/*:refs/remotes/origin/*'
                  ${git} -C "$d" fetch origin
                  ${git} -C "$d" remote set-head origin --auto
                }; f'';
              audit = ''
                !f() {
                  set -e
                  ${coreutils "echo"} '== layout =='
                  ${git} repo info layout.bare layout.shallow object.format references.format
                  ${coreutils "printf"} '\n== partial clone ==\n'
                  ${git} config --get-regexp '^remote\..*\.(promisor|partialclonefilter)$' || [ $? -eq 1 ]
                  ${coreutils "printf"} '\n== worktrees ==\n'
                  ${git} worktree list
                  ${coreutils "printf"} '\n== objects ==\n'
                  ${git} count-objects --verbose --human-readable
                  ${coreutils "printf"} '\n== structure ==\n'
                  ${git} repo structure
                }; f'';
            };
          };
        };

        home.packages = with pkgs; [
          # git-repair
          git-crypt
          git-extras
          git-filter-repo
        ];
      };
  });
}
