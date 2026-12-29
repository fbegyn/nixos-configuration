# Edit this configuration file to define what should be installed on
# your system.  Help is available in the configuration.nix(5) man page
# and in the NixOS manual (accessible by running ‘nixos-help’).

{ config, lib, pkgs, inputs, ... }:

{
  imports = [
    ../../profiles/workstation.nix
    # Include the results of the hardware scan.
    ./hardware-configuration.nix
    ../../common
    ../../common/nvidia.nix
    ../../common/steam.nix
    ../../common/scanner.nix
    ../../common/nix-builder.nix
    # ../../common/rtlsdr.nix

  ];
  # faster than the builder, so only offload on request:
  # nix build --builders @/etc/nix/machines ...
  nix.distributedBuilds = lib.mkForce false;

  home-manager.users.francis= {
    imports = [
      ../../users/francis/hm/configurations/udiskie.nix
      ../../users/francis/hm/configurations/redshift.nix
    ];
    programs.ghostty = {
      enable = true;
    };
    programs.go.env.GOPATH = "/home/francis/.go";
    home.packages = with pkgs.unstable; [
      home-manager
      nono
      claude-code
    ];
  };
  # Use the systemd-boot EFI boot loader.
  # boot.loader.systemd-boot.enable = true;
  # boot.loader.efi.canTouchEfiVariables = true;
  boot.supportedFilesystems = [ "ntfs" ];
  boot.binfmt.emulatedSystems = [ "aarch64-linux" ];
  # Recommended default from nixpkgs 26.11 on (reduces risk of data loss on import).
  boot.zfs.forceImportRoot = false;

  services.displayManager.defaultSession = pkgs.lib.mkForce "niri";
  services.displayManager.sddm.enable = true;
  services.displayManager.sddm.wayland.enable = true;
  services.desktopManager.plasma6 = {
    enable = true;
  };

  services.fwupd.enable = true;

  environment.plasma6.excludePackages = with pkgs.kdePackages; [
    plasma-browser-integration
    konsole
    elisa
  ];

  virtualisation.podman.enable = true;
  virtualisation.docker.enable = true;

  services.prometheus.exporters.node.enable = true;
  services.prometheus.exporters.node.enabledCollectors = [ "systemd" ];

  networking.hostName = "bia";
  networking.hostId = "6c19e3cb";
  # After the Greek personification of force and raw energy
  # networking.wireless.enable = true;  # Enables wireless support via wpa_supplicant.

  # The global useDHCP flag is deprecated, therefore explicitly set to false here
  # Per-interface useDHCP will be mandatory in the future, so this generated config
  # replicates the default behaviour.
  networking.useDHCP = false;
  networking.interfaces.enp4s0.useDHCP = true;
  networking.interfaces.enp10s0f3u2u1u2.useDHCP = false;

  # Configure network proxy if necessary
  # networking.proxy.default = "http://user:password@proxy:port/";
  # networking.proxy.noProxy = "127.0.0.1,localhost,internal.domain";

  # Select internationalisation properties.
  i18n.defaultLocale = "en_US.UTF-8";
  # console = {
  #   font = "Lat2-Terminus16";
  #   keyMap = "us";
  # };


  # List packages installed in system profile. To search, run:
  # $ nix search wget

  # Some programs need SUID wrappers, can be configured further or are
  # started in user sessions.
  # programs.mtr.enable = true;

  # List services that you want to enable:

  # Enable the OpenSSH daemon.
  services.openssh = {
    enable = true;
    settings.PasswordAuthentication = false;
  };

  # Let the francis user on the other machines in this repo log in, over the
  # LAN and over tailscale (port 22 is open on all interfaces below).
  users.users.francis.openssh.authorizedKeys.keys =
    lib.concatLists (lib.attrValues (import ../../vars/ssh-keys.nix));

  # Open tailscale's UDP port so peers on the LAN connect directly instead of
  # being relayed through DERP.
  services.tailscale.openFirewall = true;

  # Open ports in the firewall.
  networking.firewall.allowedTCPPorts = [
    22
    2200
  ];
  # networking.firewall.allowedUDPPorts = [ ... ];
  # Or disable the firewall altogether.
  # networking.firewall.enable = false;
  programs.steam.remotePlay.openFirewall = true;


  # configure the systems wake on lan settings
  systemd.services.wol-setup = {
    enable = true;
    description = "Configure WoL on boot";
    after = [ "network.target" ];
    serviceConfig = {
      Type = "simple";
      RemainAfterExit = "true";
      ExecStart = "${pkgs.ethtool}/bin/ethtool -s enp4s0 wol g";
    };
    wantedBy = [ "multi-user.target" ];
  };


  # This value determines the NixOS release from which the default
  # settings for stateful data, like file locations and database versions
  # on your system were taken. It‘s perfectly fine and recommended to leave
  # this value at the release version of the first install of this system.
  # Before changing this value read the documentation for this option
  # (e.g. man configuration.nix or on https://nixos.org/nixos/options.html).
  system.stateVersion = "24.11"; # Did you read the comment?
}

