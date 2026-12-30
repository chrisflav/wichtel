import Lake

open Lake DSL

package wichtel where
  version := v!"0.1.0"
  testDriver := "test"
  leanOptions := #[⟨`autoImplicit, false⟩]

-- Pinned to a revision: the storage below is written against this one's model layer.
require db from git "https://github.com/chrisflav/db" @ "c682a0a9f896884ddee367886ccbb0d118022df0"

@[default_target]
lean_lib Wichtel

@[default_target]
lean_exe wichtel where
  root := `Main

lean_lib WichtelTests where
  globs := #[.andSubmodules `WichtelTests]

lean_exe test where
  root := `Tests
