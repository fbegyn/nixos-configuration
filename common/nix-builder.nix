# nix-builder-01 (homelab-nix repo): x86_64-linux remote builder and binary cache.
# Shared by NixOS and nix-darwin. The machine's SSH host key has to be in
# builderClients in homelab-nix's hosts/nix-builder-01/configuration.nix.
{
  nix = {
    buildMachines = [{
      hostName = "nix-builder-01.begyn.internal";
      protocol = "ssh-ng";
      systems = [ "x86_64-linux" ];
      sshUser = "nix-ssh";
      sshKey = "/etc/ssh/ssh_host_ed25519_key";
      maxJobs = 2;
      # preferred over editor-01, which erebus also has
      speedFactor = 4;
      supportedFeatures = [ "nixos-test" "benchmark" "big-parallel" "kvm" ];
    }];
    settings = {
      substituters = [ "https://nix-cache.begyn.internal" ];
      trusted-public-keys = [
        "nix-cache.begyn.internal-1:6KgMBB+bNYbSFvdP/Ea2d9FATNMq3DIV4mWH5BUWGZs="
      ];
      # carry on without the builder when it is unreachable
      connect-timeout = 5;
      fallback = true;
    };
  };

  # TODO: the builder's host key, once the container exists. Without it the
  # nix daemon refuses to connect.
  # programs.ssh.knownHosts."nix-builder-01.begyn.internal".publicKey = "ssh-ed25519 ...";
}
