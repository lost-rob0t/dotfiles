% pdf2epub.pl -- the PDF -> EPUB CLI, its Home Manager install, and how it tests.
% Installed as a command via nix/home-manager/mods/pdf2epub.nix (added
% 2026-12-29).

owner('scripts/pdf2epub', 'recursively converts PDFs in a given directory to EPUB; installed as a command via nix/home-manager/mods/pdf2epub.nix').
override_note('ebook-convert', 'the only external dependency; ebook-convert comes from pkgs.calibre added to home.packages by the module').

behavior(recursive_sibling_epubs, 'every *.pdf anywhere under DIRECTORY produces the sibling .epub; output naming strips the extension case-insensitively (3.PDF -> 3.epub)').
behavior(skip_existing_without_force, 'existing .epub files are skipped unless --force is given').
behavior(failure_isolation, 'a failed conversion is reported on stderr, the partial .epub is removed (only if it did not pre-exist), and remaining conversions continue; the run exits 1 when anything failed').
behavior(not_a_directory, 'missing/empty argument or nonexistent directory exits 2; no PDFs exits 0').

regression_test('tests/pdf2epub.sh', 'fake ebook-convert shim (no calibre needed): fixture tree with top-level, nested and uppercase-extension PDFs, a pre-existing .epub, and a failing fixture; asserts conversion, skip, --force overwrite, partial-output cleanup and exit codes').
tasks_org_blocks(['pdf2epub']).

nix_package('nix/home-manager/mods/pdf2epub.nix', 'calibre in home.packages plus the generated pdf2epub wrapper; wraps scripts/pdf2epub with find/coreutils on PATH').
