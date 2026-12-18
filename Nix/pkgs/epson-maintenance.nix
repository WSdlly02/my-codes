{
  buildRustPackage,
  pkg-config,
  aws-lc,
}:
buildRustPackage {
  pname = "epson-maintenance";
  version = "1.0.0";
  src = ../../SOPs/epson-maintenance;
  cargoLock.lockFile = ../../SOPs/epson-maintenance/Cargo.lock;
  nativeBuildInputs = [ pkg-config ];
  buildInputs = [ aws-lc ];
}
