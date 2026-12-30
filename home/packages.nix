# CLI tool と global の runtime。
# nixpkgs に無い物は mise(home/mise.nix)で入れる(D6, D11)。
{ config, pkgs, ... }:
{
  home.packages = with pkgs; [
    # --- AI ---
    opencode

    # --- runtime(D11)---
    # 無印の `go` / `nodejs` / `python3` / `rustc` は release 內の「既定」で、最新ではない
    # (26.11 では go 1.27 / node 24 / python 3.14)。最新を使ふ爲に版つきの名前を指定する。
    # nixpkgs の release を更新した時は、此處の版も見直す。
    babashka
    go_1_27
    nodejs_26
    opentofu
    pnpm
    python315
    uv

    # rust は global には入れない。Rust を使ふのは ~/dev/c4se/segzi-tools だけで、
    # rust-version = 1.98.1 と wasm32 target が要る爲、project の mise.toml で入れる(rustup 經由)。

    # --- cloud ---
    awscli2
    awslogs
    google-cloud-sdk
    google-cloud-sql-proxy

    # --- database ---
    postgresql

    # --- 基本 CLI ---
    bash
    coreutils
    fswatch
    fzy
    jq
    parallel
    peco
    pstree
    ripgrep
    rlwrap
    silver-searcher-ng
    tree
    watch
    wget
    yq-go
    zstd

    # --- 開發補助 ---
    gh
    clj-kondo
    cljstyle
    container-structure-test
    git-secrets
    go-task
    hadolint
    mkcert
    nss
    shellcheck
    sshuttle
    swiftlint
    universal-ctags
    yamllint

    # --- GitHub Actions の lint ---
    ghalint
    pinact
    zizmor

    # --- media ---
    ffmpeg
    flac

    # --- formatter ---
    black

    # --- その他 ---
    sl
    (python3Packages.toPythonApplication python3Packages.huggingface-hub)
  ];

  # Playwright の browser cache は user が install できる場所に置く。
  home.sessionVariables.PLAYWRIGHT_BROWSERS_PATH = "${config.home.homeDirectory}/Library/Caches/ms-playwright";
}
