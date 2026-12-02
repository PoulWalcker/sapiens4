import Lake
open System Lake DSL

package «sapiens-behavior»

lean_lib Contracts where
  globs := #[.submodules `jobs, .submodules `io, .submodules `pure]

target utf8FileNames pkg : FilePath := do
  buildLeanO (pkg.buildDir / "c" / "Utf8FileNames.o") (← inputTextFile <| pkg.dir / "io" / "Utf8FileNames.c")

lean_exe fixtureProvider where
  root := `io.Provider
  moreLinkObjs := #[utf8FileNames]

@[test_driver, default_target]
lean_exe behavior where
  root := `Main
  needs := #[`@/fixtureProvider]
  moreLinkObjs := #[utf8FileNames]
