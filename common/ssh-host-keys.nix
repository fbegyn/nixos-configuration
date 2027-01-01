# Only identify as the post-quantum hybrid host key (ML-DSA-44 + Ed25519), which
# NixOS generates next to the RSA and Ed25519 ones. Clients need OpenSSH 10.6.
# The other keys stay on disk: agenix decrypts this host's secrets with the
# Ed25519 one. Same as modules/ssh-host-keys.nix in homelab-nix.
{ config, lib, ... }:

{
  config = lib.mkIf config.services.openssh.enable {
    services.openssh.settings.HostKeyAlgorithms = "ssh-mldsa44-ed25519";

    # without one, sshd has no key to offer and nobody gets in
    assertions = [{
      assertion = lib.any (k: k.type == "mldsa44-ed25519") config.services.openssh.hostKeys;
      message = "services.openssh.hostKeys needs an mldsa44-ed25519 key, the only type sshd offers";
    }];
  };
}
