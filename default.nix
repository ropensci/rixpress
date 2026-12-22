let
  pkgs = import (fetchTarball "https://github.com/rstats-on-nix/nixpkgs/archive/2026-05-18.tar.gz") {};
 
  rpkgs = builtins.attrValues {
    inherit (pkgs.rPackages) 
      codemetar
      codetools
      covr
      chronicler
      devtools
      diffviewer
      ellmer
      ggdag
      igraph
      jsonlite
      knitr
      languageserver
      mockery
      pkgdown
      processx
      reticulate
      rhub
      rmarkdown
      testthat
      tidyr
      urlchecker
      usethis
      visNetwork
      ;
  };

  pypkgs = builtins.attrValues {
    inherit (pkgs.python312Packages) 
      pandas
      numpy
      scikit-learn;
  };

  nixr = (pkgs.rPackages.buildRPackage {
    name = "nixr";
    src = ./nixr;
    propagatedBuildInputs = builtins.attrValues {
      inherit (pkgs.rPackages)
        curl
        jsonlite
        sys;
    };
  });

  rix = (pkgs.rPackages.buildRPackage {
    name = "rix";
    src = pkgs.fetchgit {
      url = "https://github.com/ropensci/rix/";
      rev = "365e8807b31eeb58df01369753ba3e1fbb5809ff";
      sha256 = "sha256-rvndqXBnjLvdFum3xI3PRwUVYrcOosdyeeBgIYXG7z0=";
    };
    propagatedBuildInputs = builtins.attrValues {
      inherit (pkgs.rPackages)
        codetools
        curl
        jsonlite
        sys;
    } ++ [ nixr ];
  });
  
  tex = (pkgs.texlive.combine {
    inherit (pkgs.texlive) 
      scheme-small
      inconsolata;
  });
  
  system_packages = builtins.attrValues {
    inherit (pkgs) 
      pyright
      ispell
      glibcLocales
      glibcLocalesUtf8
      nix
      pandoc
      python313
      R;
  };
  
in

pkgs.mkShell {
  LOCALE_ARCHIVE = if pkgs.system == "x86_64-linux" then "${pkgs.glibcLocales}/lib/locale/locale-archive" else "";
  LANG = "en_US.UTF-8";
   LC_ALL = "en_US.UTF-8";
   LC_TIME = "en_US.UTF-8";
   LC_MONETARY = "en_US.UTF-8";
   LC_PAPER = "en_US.UTF-8";
   LC_MEASUREMENT = "en_US.UTF-8";
   RETICULATE_PYTHON = "${pkgs.python313}/bin/python";

  buildInputs = [ rix nixr pypkgs rpkgs tex system_packages ];
  
}
