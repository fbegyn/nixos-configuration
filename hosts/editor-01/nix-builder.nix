# x86_64-linux remote builder for erebus (see nix.buildMachines there).
{ ... }:

{
  # Creates the nix-ssh user, which sshd restricts to `nix-daemon --stdio`.
  nix.sshServe = {
    enable = true;
    protocol = "ssh-ng";
    # Needed to accept unsigned store paths. A trusted user is effectively root.
    trusted = true;
    keys = [
      # TODO: public half of /var/root/.ssh/editor-01-builder on erebus. Keep it
      # out of vars/ssh-keys.nix: bia lets every key in there log in as francis.
    ];
  };
}
