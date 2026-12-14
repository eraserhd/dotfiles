{ stdenv, babashka, makeWrapper }:

stdenv.mkDerivation {
  name = "firefox-tabs";
  src = ./.;
  nativeBuildInputs = [ makeWrapper ];
  installPhase = ''
    # Not a #! script: macOS cannot run one whose interpreter is a script, as
    # bin/bb is.
    install -D firefox-tabs.bb $out/share/firefox-tabs/firefox-tabs.bb
    makeWrapper ${babashka}/bin/bb $out/bin/firefox-tabs --add-flags $out/share/firefox-tabs/firefox-tabs.bb
  '';
  doInstallCheck = true;
  installCheckPhase = ''
    status=0
    $out/bin/firefox-tabs 2>usage || status=$?
    [[ $status -eq 2 ]] && grep -q '^usage: firefox-tabs' usage
  '';
  meta.mainProgram = "firefox-tabs";
}
