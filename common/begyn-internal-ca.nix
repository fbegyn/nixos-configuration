# Root of the begyn.internal CA (step-ca on infra-01, see homelab-nix ops/pki).
# Name-constrained to begyn.internal, so trusting it can't vouch for anything else.
# Shared by NixOS and nix-darwin.
{
  security.pki.certificateFiles = [ ../pki/begyn-internal-root.crt ];
}
