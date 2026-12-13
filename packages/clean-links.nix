{ pkgs, pname }:

pkgs.stdenvNoCC.mkDerivation (finalAttrs: {
  inherit pname;

  version = "v1.2+13";

  src = pkgs.fetchzip {
    url = "https://github.com/Sh1d0w/clean-links/releases/download/${finalAttrs.version}/Clean.Links.app.zip";
    hash = "sha256-ArNT7obOvxzxzhPpvIPo/weV8opn9naojmd9L5l0Tqc=";
    stripRoot = false;
  };

  installPhase = ''
    mkdir --parents $out/Applications
    cp --recursive 'Clean Links.app' $out/Applications/
  '';

  meta = {
    homepage = "https://github.com/Sh1d0w/clean-links";
    license = pkgs.lib.licenses.mit;
    platforms = pkgs.lib.platforms.darwin;
  };
})
