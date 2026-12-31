{ pkgs, inputs, ... }:
let
  svelte-ts-mode-patch = pkgs.writeText "svelte-ts-mode.patch" ''
    diff --git a/svelte-ts-mode.el b/svelte-ts-mode.el
    --- a/svelte-ts-mode.el
    +++ b/svelte-ts-mode.el
    @@ -197,2 +197 @@
    -   '((tag_name) @font-lock-function-name-face
    -     (snippet_name) @font-lock-function-name-face)
    +   '((tag_name) @font-lock-function-name-face)
    @@ -206,17 +205,2 @@
    -   `((block_start_tag ["if" "each" "key" "snippet" "await"] @font-lock-keyword-face)
    -     (block_end_tag   ["if" "each" "key" "snippet" "await"] @font-lock-keyword-face)
    -     (block_tag       ["else" "else if" "then" "catch"]     @font-lock-keyword-face)
    -
    -     ;;  NOTE: - can future keywords like below with above as needed...
    -     ;; This is to support future attach keyword, when ready by parser lib see
    -     ;; https://github.com/tree-sitter-grammars/tree-sitter-svelte/pull/20
    -     ;; and/or can go ahead and apply patch and use and it will work
    -     (expression_tag
    -      ,(svelte-ts-mode--resolve-keywords
    -        'expression_tag
    -        '("html" "debug" "render" "const") ; known list
    -        '("attach"))                       ; new/future list
    -      @font-lock-keyword-face)
    -
    -     "as" @font-lock-keyword-face
    -     "doctype" @font-lock-keyword-face)
    +   '((special_block_keyword) @font-lock-keyword-face
    +     (as) @font-lock-keyword-face)
  '';
  svelte-ts-mode-src =
    pkgs.runCommand "svelte-ts-mode-compatible"
      {
        nativeBuildInputs = [
          pkgs.patch
          pkgs.python3
        ];
      }
      ''
        mkdir -p "$out"
        cp -R ${inputs.svelte-ts-mode}/. "$out/"
        chmod -R u+w "$out"
        cd "$out"
        patch --batch -p1 < ${svelte-ts-mode-patch}
        python3 - <<'PY'
        from pathlib import Path

        path = Path("svelte-ts-mode.el")
        source = path.read_text()
        source = source.replace(
            '["<" ">" "</" "/>" "<!"]',
            '["<" ">" "</" "/>"]',
        )
        source = source.replace(
            '     (expression ["{" "}"] @font-lock-misc-punctuation-face)\n'
            '     (entity) @font-lock-constant-face) ; html char entities, e.g. &nbsp; &copy;',
            '     (expression ["{" "}"] @font-lock-misc-punctuation-face))',
        )
        path.write_text(source)
        PY
      '';
  svelte-grammar = pkgs.runCommand "tree-sitter-svelte-emacs" { } ''
    mkdir -p "$out/lib"
    ln -s ${pkgs.tree-sitter-grammars.tree-sitter-svelte}/parser \
      "$out/lib/libtree-sitter-svelte.dylib"
    ln -s ${pkgs.tree-sitter-grammars.tree-sitter-javascript}/parser \
      "$out/lib/libtree-sitter-javascript.dylib"
    ln -s ${pkgs.tree-sitter-grammars.tree-sitter-typescript}/parser \
      "$out/lib/libtree-sitter-typescript.dylib"
    ln -s ${pkgs.tree-sitter-grammars.tree-sitter-css}/parser \
      "$out/lib/libtree-sitter-css.dylib"
    ln -s ${pkgs.tree-sitter-grammars.tree-sitter-jsdoc}/parser \
      "$out/lib/libtree-sitter-jsdoc.dylib"
  '';
in
{
  programs.emacs = {
    enable = true;
    package = pkgs.emacs;
    # init.el の use-package と對にして保守する。package.el / straight は使はない。
    extraPackages =
      epkgs: with epkgs; [
        add-node-modules-path
        ag
        cider
        clojure-mode
        company
        company-terraform
        company-web
        consult
        csv-mode
        diminish
        dockerfile-mode
        doom-themes
        editorconfig
        elscreen # evil-tabs が要る
        embark
        erlang
        evil
        evil-indent-textobject
        evil-leader
        evil-matchit
        evil-smartparens
        evil-surround
        evil-tabs
        flycheck
        github-browse-file
        go-mode
        magit
        marginalia
        markdown-mode
        nix-mode
        nixpkgs-fmt
        orderless
        origami
        osx-clipboard
        prettier-js
        projectile
        quickrun
        rust-mode
        (trivialBuild {
          pname = "svelte-ts-mode";
          version = "unstable";
          src = svelte-ts-mode-src;
        })
        smartparens
        terraform-mode
        transient
        typescript-mode
        use-package
        vertico
        vimrc-mode
        web-mode
        yaml-mode
      ];
  };

  # emacsclient 用の daemon(旧 emacsserver script の代はり)
  services.emacs = {
    enable = true;
    client.enable = false;
  };

  home.file.".emacs.d/init.el".source = ./init.el;

  # eglot が呼ぶ language server
  home.packages = with pkgs; [
    clojure-lsp
    gopls
    nil
    typescript-language-server
  ];

  home.file.".emacs.d/tree-sitter".source = "${svelte-grammar}/lib";
}
