# Shared baseline for the interactive machines (bia, ania, geras).
{ config, pkgs, ... }:

{
  imports = [
    ../common/bluetooth.nix
    ../common/eid.nix
    ../common/fonts.nix
    ../common/gpg.nix
    ../common/homelab-ssh-login.nix
    ../common/ios.nix
    ../common/moonlander.nix
    ../common/network-tools.nix
    ../common/printer.nix
    ../common/video-accel.nix
    ../common/webcam.nix

    ../users
    ../users/hm.nix
    ../users/francis
    ../users/francis/gui.nix
    ../users/francis/niri
  ];

  time.timeZone = "Europe/Brussels";

  security.polkit.enable = true;
  programs.nix-ld.enable = true;
  security.pam.loginLimits = [{
    domain = "*";
    type = "soft";
    item = "nofile";
    value = "unlimited";
  }];

  # Firefox keeps its own trust store and ignores security.pki, so the
  # begyn.internal root goes in via policy. Enabling the module is what writes
  # /etc/firefox/policies/policies.json (also needed for the eid policy), which
  # every Firefox build reads, firefox-bin from home-manager included.
  programs.firefox = {
    enable = true;
    policies.Certificates.Install = [ "${../pki/begyn-internal-root.crt}" ];
  };

  services.tailscale = {
    enable = true;
    useRoutingFeatures = "client";
  };

  home-manager.users.francis.emacs.emacsPackage = pkgs.unstable.emacs31-pgtk;
  services.emacs = {
    enable = true;
    package = config.home-manager.users.francis.emacs.package;
  };
}
