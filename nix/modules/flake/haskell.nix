{ root, inputs, ... }:
{
  imports = [
    inputs.haskell-flake.flakeModule
  ];
  perSystem = { self', lib, config, pkgs, ... }: {
    # Our only Haskell project. You can have multiple projects, but this template
    # has only one.
    # See https://github.com/srid/haskell-flake/blob/master/example/flake.nix
    haskellProjects.default = {
      # GHC 9.8.4 has been observed failing to build a working dev shell on
      # aarch64-darwin in some nixpkgs snapshots (missing lib dir in ghcWithPackages).
      # Pin to a known-good compiler via a pinned haskell package set.
      #
      # If this attr doesn't exist in your pinned nixpkgs, it will fall back to
      # the default `pkgs.haskellPackages`.
      basePackages =
        if pkgs.haskell.packages ? ghc982
        then pkgs.haskell.packages.ghc982
        else pkgs.haskellPackages;

      # To avoid unnecessary rebuilds, we filter projectRoot:
      # https://community.flake.parts/haskell-flake/local#rebuild
      projectRoot = builtins.toString (lib.fileset.toSource {
        inherit root;
        fileset = lib.fileset.unions [
          (root + /lib)
          (root + /tests)
          (root + /haskell-google-genai-client.cabal)
          (root + /LICENSE)
          (root + /README.md)
          (root + /Setup.hs)
          (root + /openapi.yaml)
        ];
      });

      # The base package set (this value is the default)
      # basePackages = pkgs.haskellPackages;

      # Packages to add on top of `basePackages`
      packages = {
        # Add source or Hackage overrides here
        # (Local packages are added automatically)
        /*
        aeson.source = "1.5.0.0" # Hackage version
        shower.source = inputs.shower; # Flake input
        */
      };

      # Add your package overrides here
      settings = {
        haskell-google-genai-client = {
          # Disable Stan - the generated code triggers many warnings
          stan = false;
          # haddock = false;
        };
        /*
        aeson = {
          check = false;
        };
        */
      };

      # Development shell configuration
      devShell = {
        hlsCheck.enable = false;
      };

      # What should haskell-flake add to flake outputs?
      autoWire = [ "packages" "apps" "checks" ]; # Wire all but the devShell
    };

    # Default package & app.
    packages.default = self'.packages.haskell-google-genai-client;
    apps.default = self'.apps.haskell-google-genai-client;
  };
}
