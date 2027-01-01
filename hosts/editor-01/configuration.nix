# Remote development workstation: CLI editors over SSH/mosh, and in the browser an
# XFCE desktop (editor.francis.begyn.internal) and VS Code
# (vscode.francis.begyn.internal).
{ lib, pkgs, ... }:

let
  sshKeys = import ../../vars/ssh-keys.nix;
in {
  imports = [
    ./hardware-configuration.nix
    ./disko.nix
    ./desktop.nix
    ./code-server.nix
    ./web.nix
    ./nix-builder.nix

    ../../profiles/server.nix
    ../../common/homelab-ssh-login.nix
    ../../common/virt.nix
  ];

  i18n.defaultLocale = "en_US.UTF-8";
  time.timeZone = "Europe/Brussels";

  networking = {
    hostName = "editor-01";
    useDHCP = false;
    # only resolvers that know begyn.internal: blocky, then knot-resolver
    nameservers = [ "10.5.1.1" "10.5.1.101" ];
    # SSH is open everywhere (services.openssh.openFirewall). HTTP(S) is open to
    # the trusted VLANs and tailscale (./web.nix), the rest only to tailscale.
    firewall = {
      enable = true;
      interfaces."tailscale0" = {
        allowedTCPPorts = [
          9100 # prometheus node exporter
        ];
        allowedUDPPortRanges = [ { from = 60000; to = 61000; } ]; # mosh
      };
    };
  };
  services.resolved.enable = true;
  systemd.network = {
    enable = true;
    networks = {
      "10-tailscale0" = {
        matchConfig.Name = "tailscale*";
        linkConfig = {
          Unmanaged = "yes";
          RequiredForOnline = "no";
        };
      };
      "30-lan" = {
        matchConfig.Name = "en*";
        address = [ "10.5.1.23/24" ];
        routes = [ { Gateway = "10.5.1.1"; } ];
        networkConfig.DHCP = "ipv6";
        linkConfig.RequiredForOnline = "carrier";
      };
    };
  };

  # Remote access
  services.openssh = {
    enable = true;
    settings = {
      PasswordAuthentication = false;
      KbdInteractiveAuthentication = false;
    };
  };
  programs.mosh = {
    enable = true;
    openFirewall = false; # tailscale only, see above
  };
  services.tailscale = {
    enable = true;
    openFirewall = true; # direct connections instead of DERP relays
  };

  users.users.francis = {
    openssh.authorizedKeys.keys = sshKeys.erebus ++ sshKeys.bia ++ sshKeys.geras;
    extraGroups = [ "podman" ];
    # Keep the user manager running without a login: the ssh-agent, the emacs
    # daemon and the tmux socket all live in /run/user/1000.
    linger = true;
  };

  # Lets the VS Code Remote-SSH server, and other prebuilt binaries, run.
  programs.nix-ld.enable = true;

  virtualisation.podman = {
    enable = true;
    dockerCompat = true;
    dockerSocket.enable = true;
    defaultNetwork.settings.dns_enabled = true;
  };

  services.prometheus.exporters.node = {
    enable = true;
    enabledCollectors = [ "systemd" ];
  };

  environment.systemPackages = [
    # TERM=xterm-ghostty when connecting from ghostty
    pkgs.unstable.ghostty.terminfo
  ];

  home-manager.users.francis = {
    imports = [ ../../users/francis/hm/dev.nix ];

    home.stateVersion = "26.11";
    programs.go.env.GOPATH = "/home/francis/.go";
    # The default pgtk build is Wayland-only in practice; this host runs X11.
    emacs.emacsPackage = pkgs.unstable.emacs31;

    home.packages = with pkgs.unstable; [
      nono
      claude-code
    ];

    # The shared shell configs assume a Wayland session.
    programs.bash.sessionVariables.MOZ_ENABLE_WAYLAND = lib.mkForce 0;
    programs.zsh.sessionVariables.MOZ_ENABLE_WAYLAND = lib.mkForce 0;
    programs.fish.interactiveShellInit = lib.mkAfter ''
      set -gx MOZ_ENABLE_WAYLAND 0
      if set -q DISPLAY
        set -gx XDG_SESSION_TYPE x11
      end
    '';
  };

  system.stateVersion = "26.11";
}
