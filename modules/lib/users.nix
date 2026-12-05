{ self, lib, ... }:
let
  mkUser =
    args@{
      username ? "delacruz",
      name ? "Hansel De La Cruz",
      email ? "18725263+hanselrd@users.noreply.github.com",
      ghToken ? null,
      ghEnterpriseToken ? null,
      glabToken ? null,
    }:
    args
    // {
      inherit
        username
        name
        email
        ghToken
        ghEnterpriseToken
        glabToken
        ;
    };
in
{
  lib = rec {
    users = rec {
      root = mkUser {
        username = "root";
        name = "root";
      };
      delacruz = mkUser {
        ghToken = lib.fileContents (self.outPath + "/secrets/gh-token");
        # glabToken = lib.fileContents (self.outPath + "/secrets/glab-token");
      };
      hansel-delacruz = mkUser {
        username = "hansel.delacruz";
        inherit (delacruz) ghToken ghEnterpriseToken glabToken;
      };
      delacruz-work = mkUser {
        email = lib.fileContents (self.outPath + "/secrets/work-email");
        # ghToken = lib.fileContents (self.outPath + "/secrets/work-gh-token");
        # ghEnterpriseToken = lib.fileContents (self.outPath + "/secrets/work-gh-enterprise-token");
        # glabToken = lib.fileContents (self.outPath + "/secrets/work-glab-token");
      };
      hansel-delacruz-work = mkUser {
        inherit (hansel-delacruz) username;
        inherit (delacruz-work)
          email
          ghToken
          ghEnterpriseToken
          glabToken
          ;
      };
    };

    eachUser =
      f:
      lib.listToAttrs (
        lib.concatMap (
          tag: lib.mapAttrsToList (name: value: lib.nameValuePair "${tag}-${name}" value) (f users.${tag})
        ) (lib.attrNames users)
      );
  };

  tests = {
    test-eachUser = {
      expr = self.lib.eachUser (_: { });
      expected = { };
    };
    test-eachUser-test = {
      expr = self.lib.eachUser (_: {
        test = { };
      });
      expected = {
        root-test = { };
        delacruz-test = { };
        hansel-delacruz-test = { };
        delacruz-work-test = { };
        hansel-delacruz-work-test = { };
      };
    };
    test-eachUser-test0-test1 = {
      expr = self.lib.eachUser (_: {
        test0 = { };
        test1 = { };
      });
      expected = {
        root-test0 = { };
        root-test1 = { };
        delacruz-test0 = { };
        delacruz-test1 = { };
        hansel-delacruz-test0 = { };
        hansel-delacruz-test1 = { };
        delacruz-work-test0 = { };
        delacruz-work-test1 = { };
        hansel-delacruz-work-test0 = { };
        hansel-delacruz-work-test1 = { };
      };
    };
  };
}
