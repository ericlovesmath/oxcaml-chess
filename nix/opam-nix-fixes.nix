_: prev:
let
  # TODO: Remove once https://github.com/tweag/opam-nix/issues/166 is fixed
  useSubfolder =
    package:
    let
      folder = package.passthru.pkgdef.x-subpath or null;
    in
    if folder == null then
      package
    else
      package.overrideAttrs { setSourceRoot = "sourceRoot=$(echo */${folder})"; };

  # TODO: Remove once gitlab.inria.fr (menhir) stops blocking downloads
  fetchurl =
    args:
    let
      url = args.url or (builtins.head args.urls);
      md5 = builtins.convertHash {
        inherit (args) hash;
        toHashFormat = "base16";
      };
      mirrored = {
        inherit (args) hash;
        name = baseNameOf url;
        url = "https://opam.ocaml.org/cache/md5/${builtins.substring 0 2 md5}/${md5}";
      };
      isInria = builtins.match "https://gitlab.inria.fr/.*" url != null;
    in
    prev.nixpkgs.fetchurl (if isInria then mirrored else args);
in
builtins.mapAttrs (_: useSubfolder) prev
// {
  nixpkgs = prev.nixpkgs // {
    inherit fetchurl;
  };
}
