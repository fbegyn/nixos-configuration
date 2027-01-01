# Accept SSH user certificates from the begyn.internal CA (step-ca on infra-01).
# Same as modules/ssh-ca.nix in homelab-nix, see docs/ssh-certificates.md there.
# Does nothing until homelab-nix's ops/pki/bootstrap-ssh.sh has put the key here.
{ lib, ... }:

let
  userCA = ../pki/begyn-internal-ssh-user-ca.pub;
  principals = {
    root = [ "homelab-admin" ];
    francis = [ "homelab-admin" ];
  };
in
{
  # through the submodule, so it only touches accounts the host defines. Any
  # account without a principal (nix-ssh, ...) refuses certificates.
  options.users.users = lib.mkOption {
    type = lib.types.attrsOf (lib.types.submodule ({ name, ... }: {
      config = lib.mkIf (builtins.pathExists userCA && principals ? ${name}) {
        openssh.authorizedPrincipals = principals.${name};
      };
    }));
  };

  config = lib.mkIf (builtins.pathExists userCA) {
    services.openssh.settings.TrustedUserCAKeys = "${userCA}";
  };
}
