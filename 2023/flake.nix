{
  description = "Flake for advent of code 2023";

  inputs = {
    nixpkgs.url = "github:NixOS/nixpkgs/454f3cb58d2ea69cfc2cda071c760e34aaa59813";
  };

  outputs = {nixpkgs, ...}: let
    system = "x86_64-linux";
    pkgs = import nixpkgs {inherit system;};
  in {
    devShells.${system}.default = pkgs.mkShell {
      buildInputs = with pkgs; [
        cargo
      ];
    };
  };
}
