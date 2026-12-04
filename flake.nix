{
  description = "typed-uuid";
  inputs = {
    nixpkgs.url = "github:NixOS/nixpkgs?ref=nixos-26.11";
    pre-commit-hooks.url = "github:cachix/pre-commit-hooks.nix";
    nixpkgs-26_05.url = "github:NixOS/nixpkgs?ref=nixos-26.05";
    nixpkgs-25_11.url = "github:NixOS/nixpkgs?ref=nixos-25.11";
    release-to-hackage.url = "github:NorfairKing/release-to-hackage";
  };

  outputs =
    { self
    , nixpkgs
    , nixpkgs-26_05
    , nixpkgs-25_11
    , pre-commit-hooks
    , release-to-hackage
    }:
    let
      system = "x86_64-linux";
      pkgsFor = nixpkgs: import nixpkgs {
        inherit system;
        overlays = [
          self.overlays.${system}
        ];
      };
      pkgs = pkgsFor nixpkgs;
    in
    {
      overlays.${system} = import ./nix/overlay.nix;
      packages.${system} = {
        default = pkgs.typedUuidRelease;
        release-to-hackage = release-to-hackage.lib.${system}.makeHackageRelease {
          packages = pkgs.haskellPackages.typedUuidPackages;
        };
      };
      checks.${system} =
        let
          backwardCompatibilityCheckFor = nixpkgs:
            let pkgs' = pkgsFor nixpkgs;
            in pkgs'.typedUuidRelease;
          allNixpkgs = {
            inherit
              nixpkgs-26_05
              nixpkgs-25_11;
          };
          backwardCompatibilityChecks = pkgs.lib.mapAttrs (_: nixpkgs: backwardCompatibilityCheckFor nixpkgs) allNixpkgs;
        in
        backwardCompatibilityChecks // {
          release = self.packages.${system}.default;
          pre-commit = pre-commit-hooks.lib.${system}.run {
            src = ./.;
            hooks = {
              hlint.enable = true;
              hpack.enable = true;
              ormolu.enable = true;
              nixpkgs-fmt.enable = true;
              nixpkgs-fmt.excludes = [ ".*/default.nix" ];
              cabal2nix.enable = true;
            };
          };
        };
      devShells.${system}.default = pkgs.haskellPackages.shellFor {
        name = "typed-uuid-shell";
        packages = p: builtins.attrValues p.typedUuidPackages;
        withHoogle = true;
        doBenchmark = true;
        buildInputs = with pkgs; [
          zlib
          cabal-install
        ] ++ self.checks.${system}.pre-commit.enabledPackages;
        shellHook = self.checks.${system}.pre-commit.shellHook;
      };
    };
}
