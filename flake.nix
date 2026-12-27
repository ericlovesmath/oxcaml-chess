# nix build         builds the engine
# nix flake check   builds it and runs the tests
# nix develop       shell with OxCaml, dune, ocamlformat and ocamllsp
#
# The first run compiles OxCaml from source, which is slow. Nothing here uses ~/.opam.
#
# How it works: opam-nix reads oxcaml-chess.opam and builds each package with Nix.
# https://github.com/tweag/opam-nix/blob/main/DOCUMENTATION.md#buildOpamProject
{
  description = "OxCaml Chess";

  # Exact revisions live in flake.lock. Upgrade them with `nix flake update`.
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
        # Makes the solver reject an outdated version above, since the repo only keeps its
        # libraries working with the latest compiler.
        # https://github.com/georgyo/avalon-bonsai/pull/35
        oxcaml = "latest";
      };

      # Only for `nix develop`. The project's own dependencies come from dune-project,
      # through the oxcaml-chess.opam that dune generates.
      editorTools = {
        ocaml-lsp-server = "*";
        ocamlformat = "*";
        # 3.3.0 adds syntax that ocaml-lsp-server 1.24.0 does not handle yet
        # https://github.com/ocaml/odoc/blob/3.3.0/src/parser/ast.ml
        odoc-parser = "3.2.2";
      };

      # Every package, resolved by opam's solver. The first repo wins, so OxCaml's patched
      # packages replace the upstream ones.
      packages =
        (opam-nix.lib.${system}.buildOpamProject {
          repos = [
            oxcaml-opam-repository
            opam-repository
          ];
        } "oxcaml-chess" ./. (compiler // editorTools)).overrideScope
          (_: prev: fixSubfolders prev // fixCompiler prev);

      # Some packages (Merlin, ocaml-compiler-libs) live in a subfolder of the compiler's
      # source. Their opam files say so in x-subpath, which opam-nix ignores.
      # https://github.com/georgyo/avalon-bonsai/pull/35
      fixSubfolders = lib.mapAttrs (
        _: package:
        if package ? passthru.pkgdef.x-subpath then
          package.overrideAttrs {
            setSourceRoot = "sourceRoot=$(echo */${package.passthru.pkgdef.x-subpath})";
          }
        else
          package
      );

      # OxCaml's Makefiles need /usr/bin/env, which Nix hides from builds on every distro.
      # Its install step also needs rsync.
      # https://github.com/tweag/opam-nix/issues/147
      # https://blog.anqou.net/2025/06/oxcaml-with-opam-nix/
      fixCompiler = prev: {
        oxcaml-compiler = prev.oxcaml-compiler.overrideAttrs (old: {
          nativeBuildInputs = old.nativeBuildInputs ++ [ pkgs.rsync ];
          postPatch = ''
            find . -name 'Makefile*' -type f \
              -exec sed -i 's@^SHELL *= */usr/bin/env bash@SHELL = bash@' {} +
          '';
        });
      };
    in
    {
      packages.${system}.default = packages.oxcaml-chess;

      # Kept out of `nix build` so a failing test does not block building the engine.
      # opam-nix turns doCheck into opam's with-test, which runs `dune build @runtest`.
      # https://github.com/tweag/opam-nix/blob/main/src/builder.nix
      checks.${system}.default = packages.oxcaml-chess.overrideAttrs { doCheck = true; };

      devShells.${system}.default = pkgs.mkShell {
        inputsFrom = [ packages.oxcaml-chess ];
        packages = map (name: packages.${name}) (lib.attrNames editorTools);
      };
    };
}
