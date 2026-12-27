# LarpCode (TUI) con nix-shell classico, senza flakes.
{ pkgs ? import <nixpkgs> { } }:
let
  # Pacchetto non ufficiale, fissato a un commit preciso.
  src = builtins.fetchGit {
    url = "https://github.com/BlockedSte899/larpcode-nix";
    ref = "main";
    rev = "185cdf217fa3bf0699d77d3ccc40a6332c45e928";
  };
  larpcode = pkgs.callPackage "${src}/larpcode-cli.nix" {
    release = builtins.fromJSON (builtins.readFile "${src}/release.json");
  };
in
pkgs.mkShell {
  packages = [ larpcode pkgs.sbcl pkgs.git pkgs.emacs-nox ];
}
