# Shared baseline for the servers (eos, selene, editor-01).
{ ... }:

{
  imports = [
    ../common/gpg.nix
    ../common/network-tools.nix

    ../users
    ../users/francis
  ];
}
