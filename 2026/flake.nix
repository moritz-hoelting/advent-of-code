{
  description = "Flake for advent of code 2026";

  inputs = {
    nixpkgs.url = "https://channels.nixos.org/nixpkgs-unstable/nixexprs.tar.zst";
  };

  outputs = {nixpkgs, ...}: let
    system = "x86_64-linux";
    pkgs = import nixpkgs {inherit system;};
    lean-fmt = pkgs.stdenv.mkDerivation {
      pname = "lean-fmt";
      version = pkgs.lean.version;

      src = pkgs.fetchFromGitHub {
        owner = "jcreinhold";
        repo = "lean-fmt";
        rev = "v${pkgs.lean.version}";
        hash = "sha256-jIgeAE5km36uFre/EPymroFNSt2ixM7v7qrM13QBD7g=";
      };

      nativeBuildInputs = with pkgs; [
        lean
      ];

      buildPhase = ''
        runHook preBuild
        lake build
        runHook postBuild
      '';

      installPhase = ''
        runHook preInstall
        install -Dm755 .lake/build/bin/lean-fmt $out/bin/lean-fmt
        runHook postInstall
      '';

      meta = {
        description = "Lean 4 code formatter and linter";
        homepage = "https://github.com/jcreinhold/lean-fmt";
        license = pkgs.lib.licenses.asl20;
        platforms = pkgs.lib.platforms.linux;
      };
    };
  in {
    devShells.${system}.default = pkgs.mkShell {
      buildInputs = with pkgs; [
        just

        # day-01 to day-07
        lean
        lean-fmt

        # day-07
        z3
      ];
    };
  };
}
