# VS Code in the browser, running as francis. nginx publishes it and handles
# logins (./web.nix); code-server itself only listens on a unix socket.
#
# Extensions come from Open VSX, so Microsoft's own (Pylance, Remote-SSH) and
# Copilot aren't available. Install the rest of the list in
# users/francis/hm/configurations/vscode on first run.
{ config, lib, pkgs, ... }:

let
  domain = "vscode.francis.begyn.internal";
  socketDir = "/run/code-server";
  socket = "${socketDir}/code-server.sock";
  user = config.users.users.francis;
in {
  services.code-server = {
    enable = true;
    package = pkgs.unstable.code-server;
    user = "francis";
    group = user.group;
    auth = "none"; # only nginx can reach the socket
    inherit socket;
    # access is controlled by the directory
    socketMode = "0666";
    disableTelemetry = true;
    disableUpdateCheck = true;
    extraEnvironment.XDG_RUNTIME_DIR = "/run/user/1000";
  };

  systemd.tmpfiles.rules = [
    "d ${socketDir} 0750 francis nginx -"
  ];

  # Extensions start language servers, linters and git from the PATH.
  systemd.services.code-server.path = [
    "/run/wrappers"
    "/etc/profiles/per-user/francis"
    "/run/current-system/sw"
  ];

  services.nginx.virtualHosts.${domain}.locations."/" = {
    proxyPass = "http://unix:${socket}";
    proxyWebsockets = true;
    extraConfig = ''
      client_max_body_size 0;
      proxy_read_timeout 1h;
    '';
  };

  # Same settings and keybindings as the desktop VS Code.
  home-manager.users.francis = { config, ... }: let
    vscodeDir = ../../users/francis/hm/configurations/vscode;
    repoDir = "${config.home.homeDirectory}/nixos-configuration";
  in {
    home.file.".local/share/code-server/User/settings.json".source =
      config.lib.file.mkOutOfStoreSymlink
        "${repoDir}/users/francis/hm/configurations/vscode/settings.json";
    home.file.".local/share/code-server/User/keybindings.json".text =
      builtins.toJSON (import "${vscodeDir}/keybindings.nix");
  };
}
