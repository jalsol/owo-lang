#!/usr/bin/env bash
set -eu

compiler=$(realpath "$1")
work=$(mktemp -d)
trap 'rm -rf "$work"' EXIT
cd "$work"

"$compiler" -help >help.out 2>help.err
grep -q 'build' help.out
test ! -s help.err
"$compiler" build -help >help.out 2>help.err
grep -Fiq 'PATH.owo' help.out
test ! -s help.err
if "$compiler" build >usage.out 2>usage.err; then
    printf 'build unexpectedly accepted a missing path\n' >&2
    exit 1
fi
test -s usage.err

printf 'scream out loud "hai"! owo\n' > hello.owo
"$compiler" build hello.owo >build.out 2>build.err
test ! -s build.out
test ! -s build.err
mkdir run
cp hello run/
(cd run && PATH=/nonexistent ./hello) >actual 2>err
printf 'hai\n' >expected
diff -u expected actual
test ! -s err

printf 'scream out loud "hai"\n' > hello.owo
status=0
"$compiler" build hello.owo >build.out 2>build.err || status=$?
test "$status" -eq 1
test ! -s build.out
grep -q '^hello\.owo:2:1: unexpected end of input$' build.err
cmp hello run/hello

printf 'scream out loud "changed"! owo\n' > hello.owo
mkdir fake
printf '#!/bin/sh\nexit 42\n' > fake/ocamlfind
chmod +x fake/ocamlfind
status=0
PATH="$work/fake:$PATH" "$compiler" build hello.owo >build.out 2>build.err || status=$?
test "$status" -eq 1
test ! -s build.out
grep -q '^hello\.owo: native link failed (exit 42)$' build.err
cmp hello run/hello
test -z "$(find . -name '.owo-build-*' -print)"

mkdir "directory with spaces"
printf 'scream out loud "quoted path"! owo\n' > "directory with spaces/name's program.owo"
"$compiler" build "directory with spaces/name's program.owo" >build.out 2>build.err &
first=$!
"$compiler" build "directory with spaces/name's program.owo" >second.out 2>second.err &
second=$!
wait "$first"
wait "$second"
test ! -s build.out
test ! -s build.err
test ! -s second.out
test ! -s second.err
"directory with spaces/name's program" >actual 2>err
printf 'quoted path\n' >expected
diff -u expected actual
test ! -s err
test -z "$(find . -name '.owo-build-*' -print)"
