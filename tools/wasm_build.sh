#!/bin/sh

set -e

names='compile interpret repl run'

cargo install --locked wasm-pack

cd wasm

mkdir -p tmp

for name in $names; do
  wasm-pack build --target web --out-name $name -- --no-default-features --features async,$name
done

wasm-pack build --target web -- --features async
jq \
  '
    . + input |
    .files += [$ARGS.positional[] | "\(.)_bg.wasm", "\(.).js", "\(.).d.ts"] |
    .exports = {".": {types: "./\(.types)", default: "./\(.main)"}} + (
      [$ARGS.positional[] | {"./\(.)": {types: "./\(.).d.ts", default: "./\(.).js"}}] | add
    ) + {"./*": "./*"}
  ' \
  pkg/package.json package.template.json \
  --args $names >tmp/package.json
mv tmp/package.json pkg

wasm-pack pack
