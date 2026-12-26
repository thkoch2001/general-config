{ pkgs, ... }:

(pkgs.emacs31.override {
  withX = false;
  withCairo = false;
  withGTK3 = false;
  withPgtk = false;
  withXwidgets = false;
  withToolkitScrollBars = false;
}).overrideAttrs (old: {
  pname = "emacs31-gpu";
  version = "wayland-31";

  src = pkgs.fetchFromCodeberg {
    owner = "ezemtsov";
    repo = "emacs";
    # tag = "v${finalAttrs.version}";
    rev = "wayland-31";
    hash = "sha256-q5tRRc7D7bWv8idREee0RRaets9JHcDIHV4g2qEWX4Y=";
  };

  patches =
    let
      excludedPatches = [
        "CVE-2026-108976.patch"
        "CVE-2024-53920.patch"
        "fix-arbitrary-code-execution-in-dot-dir-locals-dot-el-handling.patch"
        "fix-regression-after--fix-arbitrary-code-execution-in-dot-dir-locals-dot-el-handling.patch"
      ];
    in
    pkgs.lib.filter
      (p: !(pkgs.lib.any (excluded: pkgs.lib.hasInfix excluded (toString p)) excludedPatches))
      (old.patches or []);

  # Drop the image opt-outs the bare (no-GTK) build inherits, then turn the
  # backends and image support we want back on.
  configureFlags =
    pkgs.lib.filter
      (flag: !(pkgs.lib.elem flag [ "--without-gif" "--without-jpeg" "--without-png" "--without-tiff" ]))
      (old.configureFlags or [ ])
    ++ [
      "--with-rsvg"
      "--with-pwayl"
      "--with-skia"
      "--with-gif"
      "--with-jpeg"
      "--with-png"
      "--with-tiff"
    ];

  buildInputs = old.buildInputs ++ (with pkgs; [
    fontconfig
    freetype
    giflib
    libjpeg
    libpng
    libtiff
    librsvg
    skia
    libepoxy
    wayland
    wayland-protocols
    libxkbcommon
    libgbm
    libdrm
  ]);

  nativeBuildInputs = old.nativeBuildInputs ++ (with pkgs; [ autoconf automake wayland-scanner ]);

  preConfigure = (old.preConfigure or "") + ''
    ./autogen.sh
  '';
})
