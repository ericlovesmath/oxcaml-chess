# OxCaml build issues, remove once patched upstream
_: prev:
let
  # OxCaml keeps some packages in subfolders of the compiler's repo, and opam-nix ignores
  # the opam field that says which. https://github.com/georgyo/avalon-bonsai/pull/35
  useSubfolder =
    package:
    let
      folder = package.passthru.pkgdef.x-subpath or null;
    in
    if folder == null then
      package
    else
      package.overrideAttrs { setSourceRoot = "sourceRoot=$(echo */${folder})"; };

  # gitlab.inria.fr (for menhir) sends a web page instead of the file, so download from
  # opam's mirror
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
