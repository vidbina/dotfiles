# mSCP cis_lvl1 compliance script, generated from a pinned commit (VID-859).
#
# The script is generated, not vendored: mSCP's generate_guidance.py builds it
# from the pinned baseline. The generator then tries to render the guide with
# asciidoctor, which isn't there and isn't needed, so the build only checks
# that the script came out.
{ stdenvNoCC, fetchFromGitHub, python3, which }:

stdenvNoCC.mkDerivation {
  pname = "mscp-cis-lvl1";
  version = "tahoe-cf656e8";
  src = fetchFromGitHub {
    owner = "usnistgov";
    repo = "macos_security";
    rev = "cf656e844a4091868b2eeb8e6405f8f83952d08f";
    hash = "sha256-KeYoMRKT7REbYQ5exzmjEJbnPXGnY8tD4eHRcHgoyKM=";
  };
  nativeBuildInputs = [ (python3.withPackages (ps: [ ps.pyyaml ps.xlwt ])) which ];
  buildPhase = ''
    # The guide render at the end fails without asciidoctor; only the script matters.
    python3 scripts/generate_guidance.py -s baselines/cis_lvl1.yaml || true
    test -s build/cis_lvl1/cis_lvl1_compliance.sh
  '';
  installPhase = ''
    install -Dm755 build/cis_lvl1/cis_lvl1_compliance.sh $out/bin/cis_lvl1_compliance.sh
  '';
}
