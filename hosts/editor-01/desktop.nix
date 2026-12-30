# One persistent XFCE session as francis, served to the browser by KasmVNC.
# Closing the browser leaves it running. nginx publishes it, see ./web.nix.
#
# kasmvnc-credentials -> kasmvnc (X server) -> kasmvnc-session (XFCE)
#
# services.xserver.enable stays off, so the VM console remains a plain tty.
{ config, lib, pkgs, ... }:

let
  domain = "editor.francis.begyn.internal";
  display = ":1";
  port = 6901;

  kasmvnc = pkgs.fbegyn.kasmvnc;
  user = config.users.users.francis;

  stateDir = "/var/lib/kasmvnc";
  passwordFile = "${stateDir}/kasmpasswd";
  nginxAuth = "${stateDir}/nginx-auth.conf";
  xauthority = "/run/kasmvnc/Xauthority";
in {
  imports = [
    ../../common/fonts.nix
  ];

  services.xserver.desktopManager.xfce = {
    enable = true;
    enableScreensaver = false; # the Authelia login already guards the session
  };

  # nginx logs in to KasmVNC with a password nobody needs to know. Without one,
  # any local process, or a web page open in the desktop's own browser, could
  # drive the session through the loopback port.
  systemd.services.kasmvnc-credentials = {
    description = "Generate the KasmVNC password shared with nginx";
    before = [ "nginx.service" ];
    requiredBy = [ "nginx.service" ];
    path = [ kasmvnc pkgs.openssl ];
    serviceConfig = {
      Type = "oneshot";
      RemainAfterExit = true;
      StateDirectory = "kasmvnc";
      UMask = "0077";
    };
    script = ''
      if [ -s ${passwordFile} ] && [ -s ${nginxAuth} ]; then
        exit 0
      fi
      rm -f ${passwordFile} ${nginxAuth}

      password=$(openssl rand -hex 24)
      printf '%s\n%s\n' "$password" "$password" | kasmvncpasswd -u francis -w ${passwordFile}
      chown francis: ${passwordFile}

      printf 'proxy_set_header Authorization "Basic %s";\n' \
        "$(printf 'francis:%s' "$password" | openssl base64 -A)" > ${nginxAuth}
      chgrp nginx ${nginxAuth}
      chmod 0640 ${nginxAuth}
    '';
  };

  systemd.services.kasmvnc = {
    description = "KasmVNC X server";
    wantedBy = [ "multi-user.target" ];
    requires = [ "kasmvnc-credentials.service" ];
    after = [ "kasmvnc-credentials.service" ];
    # brings the session back when this restarts after a crash
    wants = [ "kasmvnc-session.service" ];
    # restarting it kills every open window
    restartIfChanged = false;
    path = [ pkgs.xauth pkgs.util-linux ];
    environment = {
      XAUTHORITY = xauthority;
      LIBGL_DRIVERS_PATH = "/run/opengl-driver/lib/dri";
    };
    preStart = ''
      rm -f ${xauthority}
      xauth add ${display} . "$(mcookie)"
    '';
    script = ''
      exec ${lib.getExe kasmvnc} ${display} ${lib.escapeShellArgs [
        "-auth" xauthority
        "-nolisten" "tcp"
        "-xkbdir" "${pkgs.xkeyboard_config}/share/X11/xkb"
        "-geometry" "1920x1080"
        "-depth" "24"
        "-desktop" "editor-01"

        "-interface" "127.0.0.1"
        "-websocketPort" (toString port)
        "-httpd" "${kasmvnc}/share/kasmvnc/www"
        "-http-header" "Cross-Origin-Embedder-Policy=require-corp"
        "-http-header" "Cross-Origin-Opener-Policy=same-origin"
        # TLS and logins are nginx's job
        "-sslOnly" "0"
        "-KasmPasswordFile" passwordFile
        "-SecurityTypes" "None"
        # every client is 127.0.0.1, so a ban would lock out nginx
        "-BlacklistThreshold" "1000000"
        # only the websocket goes through nginx; this skips the STUN lookup
        "-PublicIP" "127.0.0.1"

        "-AlwaysShared"
      ]}
    '';
    # systemd considers a simple unit started before X accepts clients
    postStart = ''
      for _ in $(seq 100); do
        [ -S /tmp/.X11-unix/X${lib.removePrefix ":" display} ] && exit 0
        sleep 0.1
      done
      exit 1
    '';
    serviceConfig = {
      User = "francis";
      Group = user.group;
      RuntimeDirectory = "kasmvnc";
      RuntimeDirectoryMode = "0700";
      # the binary runs xkbcomp from a hardcoded /usr/bin
      BindReadOnlyPaths = [ "${kasmvnc.xkbcomp}/bin:/usr/bin" ];
      Restart = "always";
      RestartSec = 2;
    };
  };

  systemd.services.kasmvnc-session = {
    description = "XFCE session on KasmVNC";
    wantedBy = [ "multi-user.target" ];
    # goes down with the X server, whose `wants` starts it again
    bindsTo = [ "kasmvnc.service" ];
    partOf = [ "kasmvnc.service" ];
    after = [ "kasmvnc.service" "systemd-user-sessions.service" ];
    restartIfChanged = false;
    environment = {
      DISPLAY = display;
      XAUTHORITY = xauthority;
      XDG_SESSION_TYPE = "x11";
      XDG_SESSION_CLASS = "user";
      XDG_SESSION_DESKTOP = "xfce";
      # let /etc/profile set the PATH, not the unit
      PATH = lib.mkForce null;
    };
    serviceConfig = {
      User = "francis";
      Group = user.group;
      WorkingDirectory = "~";
      # a real logind session, with a runtime dir and the user's D-Bus
      PAMName = "login";
      ExecStart = pkgs.writeShellScript "kasmvnc-session" ''
        . /etc/profile
        # Same command as the XFCE module's own X11 session.
        exec ${pkgs.runtimeShell} ${pkgs.xfce4-session.xinitrc}
      '';
      # logging out starts a fresh session
      Restart = "always";
      RestartSec = 2;
    };
  };

  # websockets skip the same-origin policy, and other begyn.internal sites count
  # as same-site for the login cookie
  services.nginx.commonHttpConfig = ''
    map $http_origin $editor_foreign_origin {
      default 1;
      "" 0;
      "https://${domain}" 0;
    }
  '';

  services.nginx.virtualHosts.${domain} = {
    extraConfig = ''
      if ($editor_foreign_origin) {
        return 403;
      }
    '';
    locations."/" = {
      proxyPass = "http://127.0.0.1:${toString port}";
      proxyWebsockets = true;
      extraConfig = ''
        include ${nginxAuth};
        proxy_buffering off;
        proxy_read_timeout 1h;
      '';
    };
  };

  # XFCE enables gnome-keyring, whose ssh agent conflicts with users/francis/ssh.nix.
  services.gnome.gcr-ssh-agent.enable = false;
  # So does the one xfce4-session starts itself.
  environment.etc."xdg/xfce4/xfconf/xfce-perchannel-xml/xfce4-session.xml".text = ''
    <?xml version="1.0" encoding="UTF-8"?>
    <channel name="xfce4-session" version="1.0">
      <property name="startup" type="empty">
        <property name="ssh-agent" type="empty">
          <property name="enabled" type="bool" value="false"/>
        </property>
      </property>
    </channel>
  '';

  # Software rendering, there is no GPU.
  hardware.graphics.enable = true;

  # Firefox ignores security.pki, see profiles/workstation.nix.
  programs.firefox = {
    enable = true;
    policies.Certificates.Install = [ "${../../pki/begyn-internal-root.crt}" ];
  };

  home-manager.users.francis = { config, ... }: {
    programs.ghostty = {
      enable = true;
      # in the binary cache, unlike the flake's overlay
      package = pkgs.unstable.ghostty;
    };
    xdg.configFile."ghostty/config".source = config.lib.file.mkOutOfStoreSymlink
      "${config.home.homeDirectory}/nixos-configuration/users/francis/hm/configurations/ghostty/config";
  };
}
