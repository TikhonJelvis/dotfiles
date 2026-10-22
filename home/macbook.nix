{ pkgs, ... }:
{
  imports = [
    ./base
    ./base/darwin.nix
    ./emacs/darwin.nix
  ];

  work.enable = true;

  home = {
    username = "tikhon.jelvis";
    homeDirectory = "/Users/tikhon.jelvis";
  };

  programs.git = {
    ignores = [ ".DS_Store" ];
    settings = {
      user = {
        name = "Tikhon Jelvis";
        email = "tikhon@jelv.is";
      };
      rerere.enabled = true;
    };
  };
}
