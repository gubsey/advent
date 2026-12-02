{ pkgs ? import <nixpkgs> {} }:

let
  ghcWithDeps = pkgs.haskellPackages.ghcWithPackages (ps: [
    ps.unordered-containers
    # Add other packages here, e.g., ps.hashable, ps.text
  ]);
in
pkgs.mkShell {
  buildInputs = [
    ghcWithDeps
    pkgs.haskell-language-server
    pkgs.cabal-install
    pkgs.gh
  ];
}

