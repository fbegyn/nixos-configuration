# HTTPS and logins for the desktop (./desktop.nix) and VS Code (./code-server.nix).
# Both give a shell as francis, so only the Authelia group below gets in.
#
# In homelab-nix: the DNS records (services/knot), and the OIDC client
# "oauth2-proxy-editor" in secrets/authelia/identity_providers.age.
{ config, lib, ... }:

let
  domains = [
    "editor.francis.begyn.internal"
    "vscode.francis.begyn.internal"
  ];
  allowedGroups = [ "editor-users" ];

  # Trusted VLANs. Tailnet clients using the subnet route arrive as router-02
  # (10.5.1.1); ones using the tailscale address come in on tailscale0.
  # Not listed, so refused: IoT, guests and anything over IPv6 on the LAN.
  lanSources = [
    "10.5.1.0/24" # servers
    "10.5.20.0/24" # lan
    "10.5.30.0/24" # mgmt
  ];
  ports = [ 80 443 ]; # 80 for ACME and the redirect to HTTPS

  secrets = "secrets/services/oauth2-proxy-editor";
in {
  networking.firewall = {
    interfaces."tailscale0".allowedTCPPorts = ports;
    extraCommands = lib.concatMapStrings (source: ''
      iptables -w -A nixos-fw -p tcp -s ${source} -m multiport --dports ${lib.concatMapStringsSep "," toString ports} -j nixos-fw-accept
    '') lanSources;
  };

  security.acme = {
    acceptTerms = true;
    defaults = {
      email = "francis+acme@begyn.be";
      server = "https://ca.begyn.internal:8443/acme/acme/directory";
    };
  };

  # both without a trailing newline
  age.secrets = {
    "${secrets}/client-secret".file = ../../secrets/services/oauth2-proxy-editor/client-secret.age;
    "${secrets}/cookie".file = ../../secrets/services/oauth2-proxy-editor/cookie.age;
  };

  # infra-01 directly, instead of through the public address
  networking.hosts."10.5.1.101" = [ "auth.begyn.be" ];

  # Unlike app-01's proxy there is no shared cookie domain and no redirectURL:
  # a .francis.begyn.internal cookie would also be sent to hosting-01, which is
  # on the public internet. Each site gets its own cookie and callback instead.
  services.oauth2-proxy = {
    enable = true;
    provider = "oidc";
    oidcIssuerUrl = "https://auth.begyn.be";
    clientID = "oauth2-proxy-editor";
    clientSecretFile = config.age.secrets."${secrets}/client-secret".path;
    scope = "openid profile email groups";
    # the group decides, see allowed_groups below
    email.domains = [ "*" ];
    # only nginx on localhost may set X-Forwarded-* headers
    reverseProxy = true;
    trustedProxyIP = [ "127.0.0.1" ];
    setXauthrequest = true;
    cookie = {
      # the prefix makes browsers refuse it with a domain attribute
      name = "__Host-editor";
      secretFile = config.age.secrets."${secrets}/cookie".path;
      expire = "12h0m0s";
    };
    extraConfig = {
      code-challenge-method = "S256";
      skip-provider-button = true;
      cookie-csrf-per-request = true;
      cookie-samesite = "lax";
    };
    nginx = {
      domain = lib.head domains;
      virtualHosts = lib.genAttrs domains (_: { allowed_groups = allowedGroups; });
    };
  };

  # it exits when Authelia is unreachable at startup, so keep retrying instead
  # of hitting the start limit
  systemd.services.oauth2-proxy = {
    startLimitIntervalSec = 0;
    serviceConfig.RestartSec = 10;
  };

  services.nginx = {
    enable = true;
    recommendedOptimisation = true;
    recommendedProxySettings = true;
    recommendedTlsSettings = true;
    virtualHosts = lib.genAttrs domains (domain: {
      enableACME = true;
      forceSSL = true;
      # log in on the site itself, not on nginx.domain
      locations."@redirectToAuth2ProxyLogin".return =
        lib.mkForce "307 /oauth2/start?rd=$request_uri";
      # the oauth2-proxy module only adds this one to nginx.domain
      locations."/oauth2/" = lib.mkIf (domain != config.services.oauth2-proxy.nginx.domain) {
        proxyPass = config.services.oauth2-proxy.nginx.proxy;
        extraConfig = ''
          auth_request off;
          proxy_set_header X-Scheme $scheme;
        '';
      };
    });
  };
}
