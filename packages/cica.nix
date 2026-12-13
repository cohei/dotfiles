{ pkgs, pname }:

pkgs.stdenvNoCC.mkDerivation (finalAttrs: {
  inherit pname;

  version = "5.0.3";

  src = pkgs.fetchzip {
    url = "https://github.com/miiton/Cica/releases/download/v${finalAttrs.version}/Cica_v${finalAttrs.version}.zip";
    hash = "sha256-BtDnfWCfD9NE8tcWSmk8ciiInsspNPTPmAdGzpg62SM=";
    stripRoot = false;
  };

  nativeBuildInputs = [ pkgs.installFonts ];

  meta = {
    description = "Programming font mixing Hack, DejaVu Sans Mono, Rounded Mgen+ and Noto Emoji";
    homepage = "https://github.com/miiton/Cica";
    license = pkgs.lib.licenses.ofl;
    platforms = pkgs.lib.platforms.all;
  };
})
