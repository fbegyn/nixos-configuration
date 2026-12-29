# Development subset of ../home.nix: editors, language tooling, shells and VCS,
# without mail, chat, syncthing and other personal services.
#
# The nvim, emacs and vscode configs are symlinks into ~/nixos-configuration, so
# that checkout has to exist on the machine.
{ config, pkgs, ... }:

let
  symLinkHM = path:
    config.lib.file.mkOutOfStoreSymlink
      "${config.home.homeDirectory}/nixos-configuration/users/francis/hm/${path}";
in {
  imports = [
    ./base.nix
    ./go.nix
    ./python.nix
    ./configurations/direnv.nix
    ./configurations/emacs
    ./configurations/nvim
    ./configurations/tmux
    ./configurations/vscode
  ];

  xdg.configFile = {
    "nvim/init.lua".source = symLinkHM "configurations/nvim/init.lua";
    "nvim/lua".source = symLinkHM "configurations/nvim/lua";
  };

  home.packages = with pkgs.unstable; [
    # version control
    jujutsu
    tig
    difftastic
    mergiraf
    mr
    # build tools and runtimes
    gcc
    gnumake
    nodejs_24
    tree-sitter
    # data and files
    cue
    sqlite
    rsync
    unzip
    # terminal and editor fonts
    pkgs.nerd-fonts.dejavu-sans-mono
    pkgs.nerd-fonts.fira-code
    pkgs.nerd-fonts.terminess-ttf
  ];
}
