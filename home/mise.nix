# nixpkgs に無い tool だけを mise で入れる(D6, D11)。
# 言語 runtime(go / node / python / rust)は Nix 側(home/packages.nix)。
# 此處に書いた tool は、適用後に `mise install` を實行して導入する。
{ pkgs, ... }:
let
  miseVersion = "2026.12.15";
  # nixpkgs 26.11 の mise は macOS の TLS 1.3 接續に問題がある版なので、上流 binary を使ふ。
  mise = pkgs.stdenvNoCC.mkDerivation {
    pname = "mise";
    version = miseVersion;

    src = pkgs.fetchurl {
      url = "https://github.com/jdx/mise/releases/download/v${miseVersion}/mise-v${miseVersion}-macos-arm64.tar.xz";
      hash = "sha256-XIwOa4lTHZ+wcYVq7cNJgIMmkfKQyiAP00FOfWpF9F8=";
    };

    dontUnpack = true;
    dontStrip = true;
    nativeBuildInputs = [
      pkgs.gnutar
      pkgs.xz
    ];

    installPhase = ''
      runHook preInstall
      mkdir -p unpacked
      tar -xJf "$src" -C unpacked
      miseBin="$(find unpacked -type f -name mise -print -quit)"
      test -n "$miseBin"
      install -Dm755 "$miseBin" "$out/bin/mise"
      mkdir -p "$out/lib/mise"
      touch "$out/lib/mise/.disable-self-update"
      runHook postInstall
    '';

    meta = {
      description = "Dev tools, env vars, and tasks in one CLI";
      homepage = "https://mise.jdx.dev";
      license = pkgs.lib.licenses.mit;
      mainProgram = "mise";
      platforms = [ "aarch64-darwin" ];
    };
  };
in
{
  programs.mise = {
    enable = true;
    package = mise;
    enableZshIntegration = true;

    globalConfig.tools = {
      aqua = "latest";
      # cosense CLI(nixpkgs に無い)。npm は Nix 版の nodejs を使ふ。
      "npm:@helpfeel/cosense-cli" = "latest";
      # Nix 管理の Chromium と版を揃へる。
      "npm:playwright" = pkgs.playwright.version;
    };
  };
}
