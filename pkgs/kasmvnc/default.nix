# KasmVNC server from the upstream Debian package: nixpkgs doesn't have it, and
# building it means building a patched Xorg tree plus the web client.
#
# Only the X server and its password tool are kept. Upstream's kasmvncserver Perl
# wrapper is replaced by the systemd units in hosts/editor-01/desktop.nix.
#
# Xkasmvnc runs xkbcomp from a hardcoded /usr/bin, so whatever starts it has to
# provide `passthru.xkbcomp` there.
{ lib
, stdenv
, fetchurl
, autoPatchelfHook
, dpkg
, freetype
, libbsd
, libgbm
, libGL
, libpng
, libunwind
, libxcrypt-legacy
, openssl
, pixman
, systemdLibs
, xkbcomp
, libx11
, libxau
, libxcursor
, libxdmcp
, libxext
, libxfixes
, libxfont_2
, libxrandr
, libxshmfence
, libxtst
, zlib
}:

stdenv.mkDerivation (finalAttrs: {
  pname = "kasmvnc";
  version = "1.5.2";

  src = fetchurl {
    url = "https://github.com/kasmtech/KasmVNC/releases/download/v${finalAttrs.version}/kasmvncserver_debian_trixie_${finalAttrs.version}_amd64.deb";
    hash = "sha256-btlXFjJ1CIpc5StSX4LxRQFOMolpnVds4mdFpCSUB/g=";
  };

  nativeBuildInputs = [ autoPatchelfHook dpkg ];
  buildInputs = [
    freetype
    libbsd
    libgbm
    libGL
    libpng
    libunwind
    libxcrypt-legacy
    openssl
    pixman
    (lib.getLib stdenv.cc.cc)
    systemdLibs
    libx11
    libxau
    libxcursor
    libxdmcp
    libxext
    libxfixes
    libxfont_2
    libxrandr
    libxshmfence
    libxtst
    zlib
  ];

  installPhase = ''
    runHook preInstall
    install -Dm755 -t $out/bin usr/bin/Xkasmvnc usr/bin/kasmvncpasswd
    mkdir -p $out/share/kasmvnc
    cp -r usr/share/kasmvnc/www $out/share/kasmvnc/
    runHook postInstall
  '';

  passthru = { inherit xkbcomp; };

  meta = {
    description = "Web-native VNC server";
    homepage = "https://github.com/kasmtech/KasmVNC";
    license = lib.licenses.gpl2Plus;
    sourceProvenance = [ lib.sourceTypes.binaryNativeCode ];
    platforms = [ "x86_64-linux" ];
    mainProgram = "Xkasmvnc";
  };
})
