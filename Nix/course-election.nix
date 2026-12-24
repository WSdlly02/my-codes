{
  lib,
  cacert,
  buildRustPackage,
  copyDesktopItems,
  makeDesktopItem,
  pkg-config,
  aws-lc,
  fontconfig,
  freetype,
  libxkbcommon,
  libxcb,
  libGL,
  vulkan-loader,
  wayland,
}:

let
  root = ../SOPs/course-election;
  manifest = fromTOML (builtins.readFile (root + "/Cargo.toml"));
in
buildRustPackage {
  pname = "course-election";
  version = manifest.workspace.package.version;
  # Only package sources, even when called on a checkout with a live data directory.
  src = lib.fileset.toSource {
    inherit root;
    fileset = lib.fileset.unions [
      (root + "/Cargo.toml")
      (root + "/Cargo.lock")
      (root + "/tests/fixtures/cas-mfa.json")
      (lib.fileset.fileFilter (file: file.name == "Cargo.toml" || file.hasExt "rs" || file.hasExt "svg") (
        root + "/crates"
      ))
    ];
  };
  cargoLock.lockFile = root + "/Cargo.lock";

  nativeBuildInputs = [
    pkg-config
    copyDesktopItems
  ];
  buildInputs = [
    aws-lc
    fontconfig
    freetype
    libxkbcommon
    libxcb
  ];
  preCheck = ''
    export SSL_CERT_FILE=${cacert}/etc/ssl/certs/ca-bundle.crt
  '';
  desktopItems = [
    (makeDesktopItem {
      name = "course-election";
      desktopName = "海大选课";
      comment = "上海海事大学选课和课表工具";
      icon = "course-election";
      exec = "course-election";
      categories = [ "Education" ];
    })
  ];

  postInstall = ''
    install -Dm644 crates/course-election/assets/mark.svg "$out/share/icons/hicolor/scalable/apps/course-election.svg"
  '';

  # GPUI loads the display and rendering backends at runtime.
  postFixup = ''
    patchelf --add-rpath ${
      lib.makeLibraryPath [
        libGL
        vulkan-loader
        wayland
        libxcb
      ]
    } "$out/bin/course-election"
  '';

  meta = {
    description = "Shanghai Maritime University course browser and election daemon";
    mainProgram = "course-election";
    platforms = lib.platforms.linux;
  };
}
