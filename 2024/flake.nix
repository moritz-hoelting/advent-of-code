{
  description = "Flake for advent of code 2024";

  inputs = {
    nixpkgs.url = "github:NixOS/nixpkgs/ef63f5b6fe7179015af8a2cba8e9ce3b6f1933b1";
  };

  outputs = {nixpkgs, ...}: let
    system = "x86_64-linux";
    pkgs = import nixpkgs {inherit system;};
  in {
    devShells.${system}.default = pkgs.mkShell {
      buildInputs = with pkgs; [
        just

        # day-01
        erlang
        gleam

        # day-02
        ghc
        cabal-install
        stylish-haskell

        # day-03
        zig

        # day-04
        gcc

        # day-05
        ocaml
        ocamlPackages.findlib
        ocamlPackages.ppx_inline_test
        dune_3

        # day-06
        scala_3
        sbt-with-scala-native

        # day-07
        rakudo

        # day-08
        go

        # day-09
        php

        # day-10 to day-25
        cargo
      ];
    };
  };
}
