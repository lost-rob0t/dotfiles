# Reusable nix -> Common Lisp rendering primitives.
#
# Home Manager modules use these to turn Nix options into Common Lisp source
# (for example, the starintel-server init file) without hand-escaping strings.
# Rendering is a pure string build: nothing here touches the network, the
# filesystem, or the store. Validation happens at evaluation time so a bad
# option fails `nix eval` / activation and never silently emits broken Lisp.
#
# A future checkout that wants the same mechanism reuses this file as-is
# (`import /path/to/this/lib.nix { inherit lib; }`); it does not need this
# repository.
{ lib }:

let
  # Escape text for use inside a Common Lisp string literal. All replacements
  # happen in a single pass, so replacement output never gets re-scanned.
  escape = s: lib.replaceStrings [ "\\" "\"" "\r" "\n" "\t" ] [ "\\\\" "\\\"" "\\r" "\\n" "\\t" ] s;

  stringLiteral = s: ''"${escape s}"'';
  pathLiteral = s: ''#P"${escape s}"'';

  # Validate a bare keyword/symbol token. Anything that is not a safe symbol
  # name is rejected at evaluation time.
  assertKeyword =
    s:
    assert lib.assertMsg (builtins.match "[A-Za-z][A-Za-z0-9_-]*" s != null)
      "invalid Common Lisp keyword/symbol name: ${s} (use letters/digits/_/-; must start with a letter)";
    true;

  # Validate an absolute path string (non-empty, no trailing slash).
  assertAbsolutePath =
    s:
    assert lib.assertMsg (
      lib.hasPrefix "/" s && s != "/" && !lib.hasSuffix "/" s
    ) "invalid absolute path: ${s} (must start with /, be non-root, have no trailing slash)";
    true;

  setf =
    pairs:
    let
      body = lib.concatStringsSep "\n  " (
        map (pair: "${builtins.elemAt pair 0} ${builtins.elemAt pair 1}") pairs
      );
    in
    if body == "" then "(setf)" else ''(setf\n  ${body}\n)'';
in
{
  # Render a Nix string as a Common Lisp string literal.
  string = stringLiteral;

  # Render a Nix path string as a Common Lisp read-only path literal.
  # Any non-empty path is accepted (absolute or relative); use
  # `absolutePath` when the value must be absolute.
  path = pathLiteral;

  # Render a Nix string as a Common Lisp read-only path literal, validating
  # that it is an absolute path with no trailing slash.
  absolutePath = s: builtins.seq (assertAbsolutePath s) (pathLiteral s);

  # Render a Nix string as a Common Lisp keyword (":<name>").
  keyword = s: builtins.seq (assertKeyword s) (":" + s);

  # Render a list of [variable value] pairs as one `(setf ...)` form.
  # `variable` is already the Lisp variable or package-qualified symbol
  # (e.g. "*couchdb-host*"); `value` is already a Common Lisp expression
  # (e.g. lisp.string "x", 5984, "t").
  setf = setf;
}
