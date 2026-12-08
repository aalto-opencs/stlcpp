{ rustPlatform, fetchFromGitHub }:
rustPlatform.buildRustPackage rec {
  name = "mdbook-treesitter";
  version = "1.1.0";

  src = fetchFromGitHub {
    owner = "Corpauration";
    repo = name;
    rev = "c37bd2316699b96231576ec6d22c9ebf73f782e5";
    hash = "sha256-L4Semc9nWb6m5a/4dm93RdveLDlZvLcshmP7i8q6auk=";
  };

  cargoHash = "sha256-zaJ0eS3QyEJ44T/yoEYwxiP2MFQacS6Uhu18o+CEa+c=";
}
