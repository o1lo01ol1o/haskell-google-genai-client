{ system ? builtins.currentSystem
, obelisk ? import ./.obelisk/impl {
    inherit system;
    iosSdkVersion = "16.1";
    config.allowBroken = true;
    useGHC810 = true;
  }
}:

let
  project = obelisk.reflex-platform.project ({ pkgs, ... }: {
    packages = {
      haskell-google-genai-client = ./.;
    };

    shells = {
      ghc = ["haskell-google-genai-client"];
      # ghcjs = ["haskell-google-genai-client"];
    };

    overrides = self: super: with pkgs.haskell.lib; {
      # Add any package overrides here if needed
    };
  });
in project
