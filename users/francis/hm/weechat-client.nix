{ config, lib, pkgs, ... }:

# Workstation client for the weechat on hosting-01 (modules/weechat.nix).
#
# Installs `weechat-remote`: a local weechat that connects to the server with
# /remote, over the relay "api" protocol. hosting-01 serves that protocol over
# TLS on its tailscale interface only (homelab.weechat.relay.tailscale, port
# 9002 by default, with a `tailscale cert` certificate for its MagicDNS name),
# so this machine has to be on the tailnet. The public nginx endpoint only
# proxies the "weechat" protocol for glowing-bear: /remote can't use it.
#
# It asks for the relay password and TOTP secret at launch (weechat's /remote
# generates the TOTP codes itself, so it needs the secret, not a code) and
# passes them to weechat as environment variables. hosting-01 sets a TOTP
# secret, so it's required by default. The values are
# secrets/services/weechat/relay.age and relay-totp.age.
#
# Nothing secret is written to disk: the remote options only hold ${env:...}
# references, and reconnects keep working until weechat exits. weechat
# evaluates -r commands before running them, so the references are wrapped in
# ${raw:...}: without it, /set would store the expanded secret, and relay.conf
# would hold it in plain text.
#
# The client has its own weechat home, so it doesn't mix with a local weechat.
let
  cfg = config.homelab.weechatRemote;

  # weechat splits -r arguments on ';', and /set values are double-quoted.
  safeValue = v: !(lib.hasInfix ";" v || lib.hasInfix "\"" v);

  renderValue = v:
    if lib.isBool v then (if v then "on" else "off")
    else if lib.isInt v then toString v
    else "\"${v}\"";

  # -r commands are evaluated: ${raw:...} evaluates to its content unchanged,
  # so the option stores the reference, not the secret.
  envRef = name: "\${raw:\${env:${name}}}";

  opt = "relay.remote.${cfg.name}";

  settings = {
    "${opt}.url" = cfg.url;
    "${opt}.password" = envRef "WEECHAT_REMOTE_PASSWORD";
    "${opt}.totp_secret" = if cfg.totp then envRef "WEECHAT_REMOTE_TOTP" else "";
    "${opt}.tls_verify" = cfg.tlsVerify;
    # connecting is done below, once the options are set
    "${opt}.autoconnect" = false;
  } // cfg.settings;

  # /remote add fails harmlessly when the remote already exists; it's needed
  # because relay.remote.* options can't be set before the remote exists.
  commands =
    [ "/remote add ${cfg.name} ${cfg.url}" ]
    ++ lib.mapAttrsToList (name: value: "/set ${name} ${renderValue value}") settings
    ++ [ "/remote connect ${cfg.name}" ];

  weechatRemote = pkgs.writeShellScriptBin "weechat-remote" ''
    set -eu
    IFS= read -rsp "weechat relay password: " WEECHAT_REMOTE_PASSWORD
    echo
    export WEECHAT_REMOTE_PASSWORD
    ${lib.optionalString cfg.totp ''
      IFS= read -rsp "weechat relay TOTP secret: " WEECHAT_REMOTE_TOTP
      echo
      export WEECHAT_REMOTE_TOTP
    ''}
    mkdir -p ${lib.escapeShellArg cfg.stateDir}
    exec ${cfg.package}/bin/weechat \
      --dir ${lib.escapeShellArg cfg.stateDir} \
      ${lib.concatMapStringsSep " \\\n  " (c: "-r ${lib.escapeShellArg c}") commands} \
      "$@"
  '';
in
{
  options.homelab.weechatRemote = {
    enable = lib.mkEnableOption "weechat-remote, a weechat client for a remote weechat relay";

    package = lib.mkPackageOption pkgs "weechat" { };

    name = lib.mkOption {
      type = lib.types.str;
      default = "hosting01";
      description = ''
        Name of the remote in weechat (/remote list). weechat only accepts
        letters and digits here: "hosting-01" is rejected.
      '';
    };

    url = lib.mkOption {
      type = lib.types.str;
      default = "https://hosting-01.tail89770.ts.net:9002";
      description = ''
        URL of the server's "api" relay port. With the tailscale relay on
        hosting-01 this is its MagicDNS name and
        homelab.weechat.relay.tailscale.apiPort.
      '';
    };

    totp = lib.mkOption {
      type = lib.types.bool;
      default = true;
      description = ''
        Ask for the relay TOTP secret at launch. hosting-01 sets
        homelab.weechat.relay.totpSecretFile, so logins fail without it.
      '';
    };

    tlsVerify = lib.mkOption {
      type = lib.types.bool;
      default = true;
      description = "Verify the server's TLS certificate.";
    };

    stateDir = lib.mkOption {
      type = lib.types.str;
      default = "${config.xdg.dataHome}/weechat-remote";
      defaultText = lib.literalExpression ''"''${config.xdg.dataHome}/weechat-remote"'';
      description = "weechat home for the client: its config files and logs.";
    };

    settings = lib.mkOption {
      type = with lib.types; attrsOf (oneOf [ bool int str ]);
      default = { };
      example = { "weechat.look.buffer_time_format" = "%H:%M"; };
      description = ''
        Extra weechat options for the client, as full option names. Values are
        evaluated once at startup (as -r commands are): wrap a value in
        ''${raw:...} to store it as written.
      '';
    };
  };

  config = lib.mkIf cfg.enable {
    assertions = [
      {
        assertion = builtins.match "[A-Za-z0-9]+" cfg.name != null;
        message = "homelab.weechatRemote.name can only contain letters and digits (weechat rejects anything else).";
      }
      {
        assertion = lib.all (v: !lib.isString v || safeValue v) (lib.attrValues settings);
        message = "homelab.weechatRemote: option values can't contain ';' or '\"'.";
      }
    ];

    home.packages = [ weechatRemote ];
  };
}
