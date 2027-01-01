{config, pkgs, lib, ... }:
let
  sshAuthSock = "/Users/francis/Library/Containers/com.maxgoedjen.Secretive.SecretAgent/Data/socket.ssh";
in {
  # system packages to install
  environment.systemPackages = with pkgs.unstable; [
    tmux
    ldns
    sshpass
    openssh
    nixos-generators
    mosh
  ];

  system.stateVersion = 5;

  fonts = {
    packages = with pkgs; [
      nerd-fonts.dejavu-sans-mono
      nerd-fonts.fira-code
      nerd-fonts.terminess-ttf
      terminus_font_ttf
    ];
  };

  security.pam.services.sudo_local.touchIdAuth = true;

  system.primaryUser = "francis";
  users.users.francis = {
    uid = 501;
    home = "/Users/francis";
    # shell = pkgs.bashInteractive;
  };
  users.knownUsers = [ "francis" ];
  environment = {
    shells = with pkgs; [
      bashInteractive
      fish
      "/opt/homebrew/bin/fish"
      "/opt/homebrew/bin/bash"
    ];
    systemPath = [
      "/Users/francis/.local/bin"
      "/Users/francis/.go/bin"
      "/opt/homebrew/bin"
    ];
    variables = {
      SSH_AUTH_SOCK = "${sshAuthSock}";
      PAGER = "less";
      EDITOR = "nvim";
    };
  };
  services.tailscale.enable = true;
  programs.bash = {
    enable = true;
    completion.enable = false;
    interactiveShellInit = ''
     SSH_AUTH_SOCK=${sshAuthSock}
   '';
  };
  programs.fish = {
    enable = true;
    shellAliases = {
      emacs = "${config.home-manager.users.francis.emacs.package}/Applications/Emacs.app/Contents/MacOS/Emacs";
    };
    interactiveShellInit = ''
     set SSH_AUTH_SOCK ${sshAuthSock}
   '';
  };

  # darwin specific modules
  # homebrew
  homebrew = {
    enable = true;
    onActivation = {
      autoUpdate = false;
      cleanup = "uninstall";
      upgrade = true;
    };
    global = {
      brewfile = true;
    };
    casks = [
      "telegram"
      "muesli"
      "typewhisper"
      "google-chrome"
      "visual-studio-code"
      "orbstack"
      "libreoffice"
      "tunnelblick"
      "secretive"
      "josm"
      "discord"
      "finch"
      "claude-code"
      "meld"
      "lm-studio"
      "keepassxc"
    ];
    taps = [
    ];
    brews = [
      "lima"
      "colima"
      "incus"
      "fish"
      "bash"
      "mr"
      "nono"
      "podman"
      "ffmpeg"
      "yt-dlp"
      "htop"
      "nmap"
      "gnupg"
      # "yubikey-personalization"
      "ykman"
      "librsvg"
      # "texlive"
      "pinentry-mac"
      "wget"
      "icann-rdap"
      "git-crypt"
    ];
  };
  # launchd config
  # launchd.user.envVariables.PATH = config.environment.systemPath;

  # The daemon runs the first ssh in its PATH to reach the builders, and they
  # only offer a post-quantum host key, which Apple's ssh doesn't know.
  launchd.daemons.nix-daemon.serviceConfig.EnvironmentVariables.PATH =
    "${pkgs.unstable.openssh}/bin:/usr/bin:/bin:/usr/sbin:/sbin";

  # Reuse connections to the homelab: Secretive sometimes drops a request, and
  # ssh then has no key (https://github.com/maxgoedjen/secretive/issues/863).
  # Only for francis, the nix-daemon's connections to the builders stay separate.
  programs.ssh.extraConfig = ''
    Match localuser francis host *.begyn.internal,10.5.1.*,100.*,*-01,*-02
      ControlMaster auto
      ControlPath ~/.ssh/control.d/cm-%C
      ControlPersist 10m
    Match all
  '';

  imports = [
    ../../common/homelab-known-hosts.nix
    ../../common/homelab-ssh-login.nix
    ../../common/nix-builder.nix
    ../../users/francis/variables.nix
  ];

  # Or for nix-darwin specifically, you may need:
  environment.variables = {
    LANG = "en_US.UTF-8";
    LC_ALL = "en_US.UTF-8";
  };

  # home-manager settings (darwin)
  home-manager.users.francis = {
    imports = [
      ../../users/francis/home.nix
    ];

    programs.go.env.GOPATH = "/Users/francis/.go";

    home.packages = with pkgs.unstable; [
      home-manager
      # pkgs.nodejs_26
    ];
  };


  # nix settings
  nixpkgs.hostPlatform = "aarch64-darwin";
  # services.nix-daemon.enable = true;
  nix = {
    # useDaemon = true;
    # package = pkgs.nixVersions.nix_2_29;
    package = pkgs.unstable.lixPackageSets.latest.lix;
    distributedBuilds = true;
    gc = {
      automatic = true;
      interval = { Weekday = 0; Hour = 0; Minute = 0; };
      options = "--delete-older-than 30d";
    };
    optimise.automatic = true;
    buildMachines = [
      {
        # The daemon connects as root, which can't use Secretive: it needs its
        # own key on disk.
        hostName = "editor-01";
        protocol = "ssh-ng";
        systems = [ "x86_64-linux" ];
        sshUser = "nix-ssh";
        sshKey = "/var/root/.ssh/editor-01-builder";
        maxJobs = 4;
        speedFactor = 1; # nix-builder-01 goes first (common/nix-builder.nix)
        supportedFeatures = [ "nixos-test" "benchmark" "big-parallel" "kvm" ];
      }
    ];
    settings = {
      sandbox = false;
      builders-use-substitutes = true;
      substituters = [
        "https://fbegyn-personal.cachix.org"
        "https://nix-community.cachix.org"
        "https://cache.lix.systems"
        "https://cache.flox.dev"
      ];
      trusted-public-keys = [
        "fbegyn-personal.cachix.org-1:0BEArpeI+ISsPainphPLHBozpP+zExYO6+43lLORDnI="
        "nix-community.cachix.org-1:mB9FSh9qf2dCimDSUo8Zy7bkq5CX+/rkCWyvRCYg3Fs="
        "cache.lix.systems:aBnZUw8zA7H35Cz2RyKFVs3H4PlGTLawyY5KRbvJR8o="
        "flox-cache-public-1:7F4OyH7ZCnFhcze3fJdfyXYLQw/aV7GEed86nQ7IsOs="
      ];
      trusted-users = [ "root" "francis" "@admin" ];
      experimental-features = "nix-command flakes";
      system-features = [ "big-parallel" "benchmark" "nixos-test" "apple-virt" ];
    };
    extraOptions = ''
      extra-nix-path = nixpkgs=flake:nixpkgs
      bash-prompt-prefix = (nix:$name)\040
    '' + lib.optionalString (pkgs.system == "aarch64-darwin") ''
      extra-platforms = x86_64-darwin
    '';
  };
}
