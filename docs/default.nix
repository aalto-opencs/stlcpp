{ breakpointHook, mdbook, gendoc, tree-sitter-stlcpp, mdbook-treesitter, stdenvNoCC }: stdenvNoCC.mkDerivation {
  name = "stlcpp-docs";
  src = ./.;
  nativeBuildInputs = [mdbook mdbook-treesitter gendoc breakpointHook];

  preBuild = ''
    mkdir -p treesitter
    cp -r ${tree-sitter-stlcpp} treesitter/stlcpp
    cp treesitter/stlcpp/stlcpp.so treesitter/stlcpp.so

    gendoc ${../std}/prelude.stlc
  '';

  buildPhase = ''
    runHook preBuild

    mdbook build

    runHook postBuild
  '';

  installPhase = ''
    runHook preInstall

    cp -r book $out

    runHook postInstall
  '';
}
