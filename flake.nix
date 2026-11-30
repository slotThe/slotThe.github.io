{
  inputs = {
    nixpkgs.url = "github:NixOS/nixpkgs/nixpkgs-unstable";
    git-intro = {url="git+https://gitlab.mn.tu-dresden.de/s0428072/git-introduction?submodules=1"; flake=false;};
    pandoc-sidenote = {url="git+https://codeberg.org/slotThe/pandoc-sidenote"; flake=false;};
    hakyll = {url="github:jaspervdj/hakyll"; flake=false;};
  };

  outputs = { nixpkgs, git-intro, pandoc-sidenote, hakyll, ... }:
    let
      # Only care about actual Haskell source files; this improves caching
      # behaviour.
      haskellSourceFilter = src: nixpkgs.lib.cleanSourceWith {
        inherit src;
        filter = name: type:
          let file = toString name;
              baseName = baseNameOf file;
          in nixpkgs.lib.cleanSourceFilter name type
             && (nixpkgs.lib.hasPrefix "src" baseName
                 || nixpkgs.lib.hasSuffix ".cabal" file
                 || nixpkgs.lib.hasSuffix ".project" file
                 || nixpkgs.lib.hasSuffix ".hs" file
                 || nixpkgs.lib.hasSuffix ".nix" file
             );
      };
      system = "x86_64-linux";
      pkgs   = nixpkgs.legacyPackages.${system};
      hPkgs  = pkgs.haskellPackages.extend (self: super: {
        site = self.callCabal2nix "site" (haskellSourceFilter ./.) { };
        pandoc-sidenote = self.callCabal2nixWithOptions "pandoc-sidenote" pandoc-sidenote "-f html-sidenotes" { };
        hakyll = self.callCabal2nix "hakyll" hakyll {};
      });
    in {
      # nix build
      packages.${system}.default = hPkgs.site;

      # nix develop
      devShells.${system}.default = hPkgs.shellFor {
        packages          = p: [ p.site ];
        nativeBuildInputs = [ hPkgs.haskell-language-server ];
        buildInputs       = with pkgs; [
          (python3.withPackages (p: with p;[ beautifulsoup4 brotli fonttools pygments ])) # Font compressing
          html-tidy
          imagemagick
          lftp
          linkchecker
          optipng
          zlib
          # KaTeX rendering of maths, see scripts/maths.js
          katex
          nodejs
          # Directly rendering TikZ pictures into SVGs
          (texliveBasic.withPackages (p: with p; [ scheme-basic amsmath preview pgf pgfplots tikz-cd amsfonts metafont rsfs jknapltx mathtools ]))
          poppler-utils
          rubber
        ];
        shellHook = ''
          export PROJECT_ROOT="$(pwd)"
          export NODE_PATH="${pkgs.katex}/lib/node_modules:$NODE_PATH"
          GI="./talks/git-introduction"
          ln -sf ${git-intro}/README.md "$GI.md"
          mkdir -p "$GI"
          ln -sf ${git-intro}/transcript.md "$GI/transcript.md"
        '';
      };
    };
}
