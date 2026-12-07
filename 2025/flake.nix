{
  description = "Flake for advent of code 2025";

  inputs = {
    nixpkgs.url = "github:NixOS/nixpkgs/3f87a5c5b906da16f71c8a1f9f548b87bfc35294";
  };

  outputs = {nixpkgs, ...}: let
    system = "x86_64-linux";
    pkgs = import nixpkgs {inherit system;};
  in {
    devShells.${system}.default = pkgs.mkShell {
      buildInputs = with pkgs; [
        just

        # day-01
        gfortran
        fortran-fpm

        # day-02
        fpc

        # day-03
        bash

        # day-04
        swi-prolog

        # day-05
        beam28Packages.elixir_1_19

        # day-06
        rakudo

        # day-07
        erlang
        gleam

        # day-08
        deno

        # day-09
        ghc
        cabal-install
        stylish-haskell

        # day-10
        ocaml
        ocamlPackages.ocamlformat
        ocamlPackages.findlib
        ocamlPackages.z3
        dune_3

        # day-11
        python315

        # day-12
        cargo
      ];
    };
  };
}
