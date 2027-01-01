# Post-quantum SSH host keys of the homelab, pinned for every user (and the
# nix-daemon). Shared by NixOS and nix-darwin.
#
# After reinstalling a host, or swapping router-02 for router-01 (same address):
#   ssh-keyscan -t mldsa44-ed25519 <address>
# and put "<type> <key>" in pki/ssh-host-keys/<host>.pub.
{ lib, pkgs, ... }:

let
  # every name or address used to reach a host
  hosts = {
    router-02 = [ "router-02" "router.begyn.internal" "router-02.wg.begyn.internal" "10.5.1.1" "10.5.40.1" ];
    infra-01 = [ "infra-01" "infra-01.begyn.internal" "code.svc.begyn.internal" "10.5.1.101" ];
    proxy-01 = [ "proxy-01" "proxy-01.begyn.internal" "10.5.1.102" ];
    app-01 = [ "app-01" "app-01.begyn.internal" "10.5.1.103" ];
    nix-builder-01 = [ "nix-builder-01" "nix-builder-01.begyn.internal" "10.5.1.22" ];
    editor-01 = [ "editor-01" "editor-01.begyn.internal" "10.5.1.23" ];
    hosting-01 = [ "hosting-01" "hosting-01.begyn.internal" "hosting-01.wg.begyn.internal" "100.76.41.86" "10.5.40.11" ];
    mail-01 = [ "mail-01" "mail-01.wg.begyn.internal" "100.112.141.16" "10.5.40.12" ];
    bia = [ "bia" ];
  };
  # Forgejo's git over ssh, which is infra-01's sshd behind a forwarded port
  forgejo = "code.francis.begyn.be";
in
{
  programs.ssh.knownHosts = lib.mapAttrs (name: hostNames: {
    hostNames = hostNames ++ lib.optional (name == "infra-01") "[${forgejo}]:22222";
    publicKeyFile = ../pki/ssh-host-keys + "/${name}.pub";
  }) hosts;

  # Ignore older keys of these hosts in ~/.ssh/known_hosts. Not on macOS: an ssh
  # that doesn't know the algorithm, like Apple's, refuses the whole file.
  programs.ssh.extraConfig = lib.mkIf pkgs.stdenv.hostPlatform.isLinux ''
    Host ${lib.concatStringsSep " " (lib.concatLists (lib.attrValues hosts) ++ [ forgejo ])}
      HostKeyAlgorithms ssh-mldsa44-ed25519
    Host *
  '';
}
