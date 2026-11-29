{
  pkgs ? import <nixpkgs> { },
}:

pkgs.haskell.lib.compose.justStaticExecutables (pkgs.haskellPackages.callPackage ./pastebin.nix { })
