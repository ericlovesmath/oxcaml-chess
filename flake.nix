{
  description = "OxCaml Chess";

  inputs = {
    opam-nix.url = "github:tweag/opam-nix";
    nixpkgs.follows = "opam-nix/nixpkgs";
    opam-repository = {
      url = "github:ocaml/opam-repository";
      flake = false;
    };
    oxcaml-opam-repository = {
      url = "github:oxcaml/opam-repository";
      flake = false;
    };
  };

  outputs =
    {
      nixpkgs,
      opam-nix,
      opam-repository,
      oxcaml-opam-repository,
      ...
    }:
    let
      inherit (nixpkgs) lib;
      system = "x86_64-linux";
      pkgs = nixpkgs.legacyPackages.${system};

      compiler = {
        ocaml-variants = "5.4.0+ox";
        # Makes the solver reject an outdated version above
        oxcaml = "latest";
      };

      editorTools = {
        ocaml-lsp-server = "*";
        ocamlformat = "*";
        # 3.3.0 adds syntax that ocaml-lsp-server 1.24.0 does not handle yet
        odoc-parser = "3.2.2";
      };

      packages =
        (opam-nix.lib.${system}.buildOpamProject {
          repos = [
            oxcaml-opam-repository
            opam-repository
          ];
        } "oxcaml-chess" ./. (compiler // editorTools)).overrideScope
          (import ./nix/opam-nix-fixes.nix);
    in
    {
      packages.${system}.default = packages.oxcaml-chess;

      # Allow `nix build` to build even when tests fail
      checks.${system}.default = packages.oxcaml-chess.overrideAttrs { doCheck = true; };

      devShells.${system}.default = pkgs.mkShell {
        inputsFrom = [ packages.oxcaml-chess ];
        packages = map (name: packages.${name}) (lib.attrNames editorTools) ++ [
          pkgs.linuxPackages.perf
        ];
      };
    };
}
