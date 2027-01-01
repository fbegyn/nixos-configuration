# Client side of the SSH certificates: `homelab-ssh-login` signs this machine's
# existing public key through Authelia, and ssh offers the result to the homelab.
# Shared by NixOS and nix-darwin. In /etc, so ~/.ssh/config stays hand-written.
{ pkgs, ... }:

let
  login = pkgs.writeShellApplication {
    name = "homelab-ssh-login";
    runtimeInputs = [ pkgs.step-cli pkgs.openssh pkgs.coreutils ];
    text = ''
      cert=$HOME/.ssh/homelab-cert.pub

      if [ "''${1:-}" = -h ] || [ "''${1:-}" = --help ]; then
        cat <<EOF
      Usage: homelab-ssh-login [-f] [step ssh certificate options]
        -f         renew even if the certificate is still good for an hour
        --console  log in from a browser on another device

      Signs ~/.ssh/homelab.pub if it exists, otherwise ~/.ssh/id_ed25519.pub.
      The private key can live in an agent: save its line of 'ssh-add -L' as
      ~/.ssh/homelab.pub.
      EOF
        exit 0
      fi

      if [ "''${1:-}" = -f ]; then
        shift
      else
        # 0: needs renewal, 1: still good, 2: no certificate yet
        rc=0
        step ssh needs-renewal "$cert" --expires-in 1h 2>/dev/null || rc=$?
        if [ "$rc" = 1 ]; then
          ssh-keygen -L -f "$cert" | grep Valid
          exit 0
        fi
      fi

      for key in "$HOME/.ssh/homelab.pub" "$HOME/.ssh/id_ed25519.pub" ""; do
        if [ -e "$key" ]; then break; fi
      done
      if [ -z "$key" ]; then
        echo "no public key to sign, see homelab-ssh-login --help" >&2
        exit 1
      fi

      # ssh can only use the certificate with the private key: in the agent, next
      # to the public key, or in one of the usual files. Ask the agent more than
      # once, Secretive sometimes drops a request
      # (https://github.com/maxgoedjen/secretive/issues/863).
      read -r _ blob _ < "$key" || true # no newline at the end is fine
      has_private_key() {
        local try rc keys pub other
        if [ -e "''${key%.pub}" ]; then return 0; fi
        for pub in "$HOME"/.ssh/id_*.pub; do
          if [ -e "$pub" ] && [ -e "''${pub%.pub}" ]; then
            read -r _ other _ < "$pub" || true
            if [ "$other" = "$blob" ]; then return 0; fi
          fi
        done
        for try in 1 2 3 4 5; do
          rc=0
          keys=$(ssh-add -L 2>/dev/null) || rc=$?
          if [[ "$keys" == *" $blob"* ]]; then return 0; fi
          # 0: the agent answered, 1: it failed or is empty, 2: no agent
          if [ "$rc" != 1 ]; then return 1; fi
          sleep "0.$try"
        done
        return 1
      }
      if ! has_private_key; then
        echo "no private key for $key in the agent or ~/.ssh, not signing it:" >&2
        ssh-keygen -lf "$key" >&2
        echo "compare with 'ssh-add -l', see homelab-ssh-login --help" >&2
        exit 1
      fi

      # step writes the certificate next to the key
      work=$(mktemp -d)
      trap 'rm -rf "$work"' EXIT
      cp "$key" "$work/homelab.pub"
      step ssh certificate francis "$work/homelab.pub" --sign --no-agent --force \
        --provisioner authelia \
        --ca-url https://ca.begyn.internal:8443 \
        --root ${../pki/begyn-internal-root.crt} \
        "$@"
      install -m 0644 "$work/homelab-cert.pub" "$cert"
      ssh-keygen -L -f "$cert" | grep Valid
    '';
  };
in
{
  environment.systemPackages = [ login ];

  # Without an IdentityFile: ssh finds the private key for the certificate
  # itself, and keeps trying the usual keys.
  programs.ssh.extraConfig = ''
    Host *.begyn.internal 10.5.1.* 100.* *-01 *-02
      CertificateFile ~/.ssh/homelab-cert.pub
    Host *
  '';
}
