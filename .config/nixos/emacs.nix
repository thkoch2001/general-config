{ pkgs, upkgs, ... }:
let
  emacs-gpu = pkgs.callPackage (import ./packages/emacs-gpu.nix) {
    pkgs=upkgs;
  };
  myEmacs = pkgs.emacs31-pgtk;
  # myEmacs = emacs-gpu; # ezemtsov's skia Emacs
  myEmacsPackages = pkgs.emacsPackagesFor myEmacs;
  ghostel = upkgs.emacsPackages.ghostel;
in
(with pkgs; myEmacsPackages.emacsWithPackages (
  epkgs:
  (with epkgs.elpaPackages; [
#    ace-window
#    company
    # inspector
    # org # included in emacs
    # org-modern # https://github.com/minad/org-modern
    # tree-inspector
  ]) ++ (with epkgs.melpaPackages; [
#    apache-mode
#    atomic-chrome
    casual-suite
    # ednc # TODO https://github.com/sinic/ednc
#    elfeed
#    elisp-def # TODO https://github.com/Wilfred/elisp-def
#    envrc
#    git-auto-commit-mode
#    graphviz-dot-mode
    # haskell-mode
#    helpful
#    keycast # TODO https://github.com/tarsius/keycast
    lgr # dependency of rau
#    literate-calc-mode # TODO https://irreal.org/blog/?p=14195
    magit
    markdown-mode
    mixed-pitch
#    nerd-icons
    nix-mode
#    nov
    # ollama-buddy # AI
#    package-lint
    paredit
#    rainbow-delimiters
    rust-mode
    solarized-theme
    # systemd
#    telega
    treemacs
#    trust-manager
    visual-fill-column
#    yaml-mode
#    yasnippet-snippets
#    zig-mode
  ]) ++ (with epkgs.nongnuPackages; [
    # eat # emulate a terminal https://codeberg.org/akib/emacs-eat
    # TODO
    # https://www.grothe.us/presentations/emacsconf-202512-emacs-private-ai.pdf
    # gptel
#    ws-butler
  ]) ++ [
    ghostel
    # TODO
    # https://github.com/dakra/ghostel
    # https://dakra.github.io/ghostel/
  ]
  /*
    pandoc-mode?

    Debian emacs packages not yet installed by nix:
    elpa-avy
    elpa-bar-cursor
    elpa-bind-key
    elpa-bm
    elpa-dap-mode
    elpa-dash
    elpa-debian-el
    elpa-diminish
    elpa-dpkg-dev-el
    elpa-elisp-refs
    elpa-epl
    elpa-esxml
    elpa-git-modes
    elpa-gitattributes-mode
    elpa-gitconfig-mode
    elpa-gitignore-mode
    elpa-ht
    elpa-htmlize
    elpa-hydra
    elpa-jinja2-mode
    elpa-let-alist
    elpa-lsp-haskell
    elpa-lsp-java
    elpa-lsp-mode
    elpa-lsp-treemacs
    elpa-lsp-ui
    elpa-lv
    elpa-magit-annex
    elpa-org-drill
    elpa-php-mode
    elpa-pkg-info
    elpa-posframe
    elpa-projectile
    elpa-rainbow-mode
    elpa-request
    elpa-s
    elpa-seq
    elpa-spinner
    elpa-system-packages
    elpa-world-time-mode
    elpa-yasnippet-snippets
    elpa-git-commit
    elpa-magit
    elpa-magit-section
    auctex
  */
)).overrideAttrs (old: {
  passthru = (old.passthru or {}) // {
    ghostelFish = "${ghostel}/share/emacs/site-lisp/elpa/ghostel-${ghostel.version}/etc/shell/ghostel.fish";
  };
})
