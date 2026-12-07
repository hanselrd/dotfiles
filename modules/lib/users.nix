{ self, lib, ... }:
let
  mkUser =
    args@{
      username ? "delacruz",
      name ? "Hansel De La Cruz",
      email ? "18725263+hanselrd@users.noreply.github.com",
      ghToken ? null,
      ghEnterpriseToken ? null,
      glabHost ? null,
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
        glabHost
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
      delacruz = mkUser { ghToken = lib.fileContents (self.outPath + "/secrets/gh-token"); };
      hansel-delacruz = mkUser {
        username = "hansel.delacruz";
        inherit (delacruz)
          ghToken
          ghEnterpriseToken
          glabHost
          glabToken
          ;
      };
      delacruz-work = mkUser {
        email = lib.fileContents (self.outPath + "/secrets/work-email");
        glabHost = lib.fileContents (self.outPath + "/secrets/work-glab-host");
        glabToken = lib.fileContents (self.outPath + "/secrets/work-glab-token");
      };
      hansel-delacruz-work = mkUser {
        inherit (hansel-delacruz) username;
        inherit (delacruz-work)
          email
          ghToken
          ghEnterpriseToken
          glabHost
          glabToken
          ;
      };
    };

    eachUser =
      f:
      lib.listToAttrs (
        lib.concatMap (
          tag: lib.mapAttrsToList (name: value: lib.nameValuePair "${name}-${tag}" value) (f users.${tag})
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
        test-root = { };
        test-delacruz = { };
        test-hansel-delacruz = { };
        test-delacruz-work = { };
        test-hansel-delacruz-work = { };
      };
    };
    test-eachUser-test0-test1 = {
      expr = self.lib.eachUser (_: {
        test0 = { };
        test1 = { };
      });
      expected = {
        test0-root = { };
        test0-delacruz = { };
        test0-hansel-delacruz = { };
        test0-delacruz-work = { };
        test0-hansel-delacruz-work = { };
        test1-root = { };
        test1-delacruz = { };
        test1-hansel-delacruz = { };
        test1-delacruz-work = { };
        test1-hansel-delacruz-work = { };
      };
    };
  };
}
