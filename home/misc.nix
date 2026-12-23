# 小さな dotfile(旧 roles/editorconfig、roles/the_silver_searcher、roles/python の uv.toml、roles/dev_dir)。
{ lib, ... }:
{
  # ~/.editorconfig(全 project に效く)
  editorconfig = {
    enable = true;
    settings = {
      "*" = {
        charset = "utf-8";
        end_of_line = "lf";
        indent_size = 2;
        indent_style = "space";
        insert_final_newline = true;
        trim_trailing_whitespace = true;
      };
      "*.go".indent_style = "tab";
      "*.md".trim_trailing_whitespace = false;
      "Makefile".indent_style = "tab";
    };
  };

  # ~/.agignore(the_silver_searcher)
  home.file.".agignore".text = ''
    *.js.map
    *.mjs.map
    *.tsbuildinfo
    target/
  '';

  # ~/.config/uv/uv.toml(uv。公開から 1 日經つた package だけを使ふ)
  xdg.configFile."uv/uv.toml".source = ./uv/uv.toml;

  # ~/.npmrc(npm。公開から 1 日經つた version だけを使ふ)
  home.file.".npmrc".text = ''
    min-release-age=1
  '';

  # pnpm の global 設定(macOS では ~/Library/Preferences/pnpm/config.yaml)。
  # minimumReleaseAge は分単位。1 日 = 1440 分。
  home.file."Library/Preferences/pnpm/config.yaml".text = ''
    minimumReleaseAge: 1440
  '';

  # ~/dev(project の置き場)
  home.activation.devDir = lib.hm.dag.entryAfter [ "writeBoundary" ] ''
    mkdir -p "$HOME/dev"
  '';
}
