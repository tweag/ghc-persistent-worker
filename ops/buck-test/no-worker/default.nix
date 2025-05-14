# Test that the `ghc-proxy` executable works as a replacement for vanilla GHC.
#
# Expected failure: the Template Haskell splice in `L2` needs the bytecode of `L1` from the package DB, which requires
# either the package DB bytecode patch in GHC, or gbc support in `getLinkDeps`.
# Without either, GHC cannot load the closure of `l1`.
# Once one of those is available, this should become `step_bb_success "" --config=ghc-worker.enable=false` again.
{...}: {
  build = ''
  exit_code 3
  output_ignore
  describe 'Run a Buck build without the worker, expecting the TH dependency link failure'
  error_match 'dependency unresolved'
  step_bb "" --config=ghc-worker.enable=false
  '';
}

