{
  lib,
  pkgs,
  config,
  inputs,
  ...
}:
let
  emacsPkg = (
    pkgs.emacs.override {
      withNativeCompilation = true;
      withPgtk = true;
      withTreeSitter = true;
    }
  );
  emacs = (pkgs.emacsPackagesFor emacsPkg).emacsWithPackages (epkgs: [
    epkgs.pretty-sha-path
    epkgs.tree-sitter-langs
    (epkgs.treesit-grammars.with-grammars (
      p: with p; [
        tree-sitter-php
        tree-sitter-bash
        tree-sitter-astro
        tree-sitter-go
        tree-sitter-nix
        tree-sitter-java
        tree-sitter-javascript
        tree-sitter-typescript
        tree-sitter-tsx
        tree-sitter-vue
        tree-sitter-erlang
        tree-sitter-clojure
        tree-sitter-dockerfile
        tree-sitter-yaml
        tree-sitter-proto
        tree-sitter-typst
        tree-sitter-markdown-inline
        tree-sitter-markdown
        tree-sitter-rust
        tree-sitter-lua
        tree-sitter-c
        tree-sitter-json
        tree-sitter-python
        tree-sitter-ruby
        tree-sitter-toml
        tree-sitter-css
      ]
    ))
  ]);
  jdk = config.my.langs.java.jdk;
  langs = config.my.langs;
in
{
  options = {
    my.emacs.defaultEditor = lib.mkOption {
      type = lib.types.bool;
      default = false;
      description = ''
        Whether to configure {command}`emacsclient` as the default
        editor using the {env}`EDITOR` environment variable.
      '';
    };
  };

  services.emacs = {
    enable = true;
    package = emacs;
    client.enable = true;
    defaultEditor = config.my.emacs.defaultEditor;
  };

  programs.emacs = {
    enable = true;
    package = emacs;
  };

  programs.direnv = {
    enable = true;
    nix-direnv.enable = true;
    enableBashIntegration = config.my.bash.enable;
  };

  home.packages = [
    pkgs.nixd
    pkgs.nixfmt
    pkgs.clang
  ]
  ++ lib.optionals langs.rust.enable [
    (inputs.fenix.complete.withComponents [
      "cargo"
      "clippy"
      "rust-src"
      "rustc"
      "rustfmt"
    ])
    pkgs.rust-analyzer
  ]
  ++ lib.optionals langs.go.enable [
    pkgs.gopls
  ]
  ++ lib.optionals langs.erlang.enable [
    pkgs.erlang-language-platform
  ]
  ++ lib.optionals langs.js.enable [
    pkgs.astro-language-server
    pkgs.vue-language-server
  ]
  ++ lib.optionals langs.java.enable [
    pkgs.jdt-language-server
  ];
}
