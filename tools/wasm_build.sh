#!/bin/sh

set -e

features='compile interpret repl run'

cargo install --locked wasm-pack

cd wasm

mkdir -p tmp

for feature in $features; do
  wasm-pack build --target web --no-pack --out-name $feature -- --no-default-features --features async,$feature
done

wasm-pack build --target web -- --features async
jq '
  . + input |
  .files += [$ARGS.positional[] | "\(.)_bg.wasm", "\(.).js", "\(.).d.ts"] |
  .exports = {".": {types: "./\(.types)", default: "./\(.main)"}} + (
    [$ARGS.positional[] | {"./\(.)": {types: "./\(.).d.ts", default: "./\(.).js"}}] | add
  ) + {"./*": "./*"}
' pkg/package.json package.template.json --args $features >tmp/package.json
mv tmp/package.json pkg
cp ../LICENSE pkg

wasm-pack pack
