# Tangled from README.org
# The Touch ID approval broker for the self-hosted runner (VID-855).
{ stdenv, swift }:

stdenv.mkDerivation {
  pname = "github-runner-approval-broker";
  version = "1";
  src = ./approval-broker.swift;
  dontUnpack = true;
  nativeBuildInputs = [ swift ];
  buildPhase = ''
    runHook preBuild
    swiftc -O -o github-runner-approval-broker "$src"
    runHook postBuild
  '';
  installPhase = ''
    runHook preInstall
    install -Dm755 github-runner-approval-broker "$out/bin/github-runner-approval-broker"
    runHook postInstall
  '';
  meta.mainProgram = "github-runner-approval-broker";
}
