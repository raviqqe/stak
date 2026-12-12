#!/bin/sh

set -ex

update_bytecode() (
  bytecode_file=compiler/src/compile.bc

  cat prelude.scm compile.scm | stak compile.scm >$bytecode_file

  git add -f $bytecode_file
)

update_cargo_toml() (
  for directory in $(git ls-files '*/src/main.rs' | sed s%/src/main.rs%%) wasm; do
    file=$directory/Cargo.toml

    for profile in dev release; do
      cat <<EOF
[profile.$profile]
codegen-units = 1
lto = true
opt-level = 3
panic = "abort"
strip = true

[profile.$profile.build-override]
opt-level = 3
debug-assertions = false
overflow-checks = false
EOF

      # Cargo warns about profile overrides for packages that a crate does not depend on.
      if [ $directory != compress ]; then
        cat <<EOF

[profile.$profile.package.libm]
opt-level = "s"
EOF
      fi
    done >>$file

    git add $file
  done
)

update_bytecode
update_cargo_toml

git config user.email action@github.com
git config user.name 'GitHub Action'
git commit -m release

cargo install --locked cargo-workspaces

cargo workspaces publish -y --publish-as-is "$@"
