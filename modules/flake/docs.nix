# The repo's docs as an mdBook site: README.md, docs/, modules/kubernetes/docs/
# and an option reference built with nixosOptionsDoc. Published to GitHub
# Pages by `nur docs publish`.
#
#   nix build .#docs     # site in result/share/doc/dotfiles
#   nur docs             # build and open it
#   nix build .#docs-markdown   # just the option pages (also used by `nur site`)
#
# Options come from a real host's evaluation (inspernix), filtered to those
# declared in this repo, so nixpkgs/home-manager options are left out. The
# `host` tree is identical on every host, so one host is enough.
{ inputs, lib, ... }:
let
  inherit (inputs) self;

  # A host with a standalone homeConfigurations entry (not home-manager.embedded).
  docHost = "inspernix";
  nixosOptions = self.nixosConfigurations.${docHost}.options;
  homeOptions = self.homeConfigurations."duck@${docHost}".options;

  repoUrl = "https://github.com/duck1123/dotfiles/blob/master";

  # Only the hand-written docs, so other edits don't rebuild the book
  docsSrc = lib.fileset.toSource {
    root = ../..;
    fileset = lib.fileset.unions [
      ../../README.md
      (lib.fileset.fileFilter (f: f.hasExt "md") ../../docs)
      (lib.fileset.fileFilter (f: f.hasExt "md") ../kubernetes/docs)
    ];
  };

  # Sidebar order (file stems); unlisted pages follow alphabetically. Keep in
  # step with site-pages in scripts/nur.nu.
  docsOrder = [
    "setup"
    "architecture"
    "nur_commands"
    "secrets"
    "nas"
  ];
  k8sOrder = [
    "architecture"
    "deployment-workflow"
    "bootstrap"
  ];
  src = "${toString self.outPath}/";

  # "/nix/store/...-source/modules/x.nix, via option flake.modules..." -> "modules/x.nix"
  repoPath =
    declaration:
    let
      path = toString declaration;
    in
    if lib.hasPrefix src path then
      lib.head (lib.splitString ", via option" (lib.removePrefix src path))
    else
      null;

  # Modules from flake inputs that are imported as plain attrsets get the
  # importing file as their declaration, so they'd pass the path test above.
  fromInputs = [
    "programs.zen-browser" # zen-browser homeModule, imported in modules/base.nix
    "programs.lookapp" # lookapp nixosModule, imported in modules/flake/environments.nix
  ];

  fromRepo =
    option:
    lib.any (d: repoPath d != null) option.declarations
    && !lib.elem (lib.concatStringsSep "." (lib.take 2 option.loc)) fromInputs;

  # `hosts` and `identities` are read-only mirrors of the registries; their
  # schema is already documented under `host` and `host.identity`.
  mirrors = [
    "hosts"
    "identities"
  ];

  mkDoc =
    options: keep: pkgs:
    pkgs.nixosOptionsDoc {
      inherit options;
      warningsAreErrors = false;
      transformOptions =
        option:
        option
        // {
          visible = option.visible && fromRepo option && keep (lib.head option.loc);
          declarations = map (
            d:
            let
              path = repoPath d;
            in
            if path == null then
              d
            else
              {
                name = path;
                url = "${repoUrl}/${path}";
              }
          ) option.declarations;
        };
    };

  pages = [
    {
      file = "host.md";
      title = "Host options";
      intro = ''
        The `host` option every NixOS and home-manager module sees. Hosts set it in
        `hosts/<hostname>.nix`; features appear here as `host.features.<name>`.
      '';
      doc = mkDoc nixosOptions (top: top == "host");
    }
    {
      file = "nixos.md";
      title = "NixOS options";
      intro = "Other NixOS options declared in this repo.";
      doc = mkDoc nixosOptions (top: top != "host" && !lib.elem top mirrors);
    }
    {
      file = "home-manager.md";
      title = "Home Manager options";
      intro = "Other home-manager options declared in this repo.";
      doc = mkDoc homeOptions (top: top != "host" && !lib.elem top mirrors);
    }
  ];

  bookToml = ''
    [book]
    title = "Dotfiles"
    src = "src"

    [output.html]
    no-section-label = true
    site-url = "/dotfiles/"
    git-repository-url = "https://github.com/duck1123/dotfiles"

    [output.html.search]
    limit-results = 50
  '';

  optionsReadme = ''
    # Option reference

    Generated from the module declarations in this repo by `nixosOptionsDoc`,
    using the `${docHost}` configuration. Defaults are shown as that
    evaluation computes them. Rebuild with `nix build .#docs` or `nur docs`.
  '';
in
{
  perSystem =
    { pkgs, system, ... }:
    lib.optionalAttrs (system == "x86_64-linux") (
      let
        # The option pages as plain Markdown, one file per entry in `pages`.
        # Shared by the mdBook site below and `nur site` (Doccupine).
        docsMarkdown = pkgs.runCommand "dotfiles-docs-markdown" { } ''
          mkdir -p $out
          ${lib.concatMapStrings (page: ''
            {
              printf '# %s\n\n%s\n' ${lib.escapeShellArg page.title} ${lib.escapeShellArg page.intro}
              cat ${(page.doc pkgs).optionsCommonMark}
            } > $out/${page.file}
          '') pages}
        '';
      in
      {
        packages.docs-markdown = docsMarkdown;

        packages.docs =
          pkgs.runCommand "dotfiles-docs"
            {
              nativeBuildInputs = [
                pkgs.mdbook
                pkgs.python3
              ];
            }
            ''
              mkdir -p book/src
              cp ${pkgs.writeText "book.toml" bookToml} book/book.toml
              python3 ${./docs-book.py} \
                --repo ${docsSrc} \
                --options ${docsMarkdown} \
                --options-readme ${pkgs.writeText "README.md" optionsReadme} \
                --out book/src \
                --repo-url ${repoUrl} \
                --docs-order ${lib.concatStringsSep "," docsOrder} \
                --k8s-order ${lib.concatStringsSep "," k8sOrder} \
                --options-order ${lib.concatMapStringsSep "," (page: lib.removeSuffix ".md" page.file) pages}
              mdbook build book --dest-dir $out/share/doc/dotfiles
            '';
      }
    );
}
