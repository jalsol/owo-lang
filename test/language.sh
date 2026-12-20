#!/usr/bin/env bash
set -eu

compiler=$(realpath "$1")
examples=$(realpath "$2")
work=$(mktemp -d)
trap 'rm -rf "$work"' EXIT
cd "$work"

check_status() {
    expected_status=$1
    shift
    actual_status=0
    "$@" >actual.out 2>actual.err || actual_status=$?
    if [ "$actual_status" -ne "$expected_status" ]; then
        printf '%s: expected exit %d, got %d\n' "$case_name" "$expected_status" "$actual_status" >&2
        cat actual.out actual.err >&2
        exit 1
    fi
}

build() {
    check_status 0 "$compiler" build "$case_name.owo"
    diff -u /dev/null actual.out
    diff -u /dev/null actual.err
}

success() {
    case_name=$1
    expected=$2
    input=${3-}
    cat > "$case_name.owo"
    build
    printf '%s' "$input" | check_status 0 "./$case_name"
    printf '%s' "$expected" >expected.out
    diff -u expected.out actual.out
    diff -u /dev/null actual.err
}

runtime_error() {
    case_name=$1
    expected=$2
    input=${3-}
    stdout=${4-}
    cat > "$case_name.owo"
    build
    printf '%s' "$input" | check_status 1 "./$case_name"
    printf '%s' "$stdout" >expected.out
    diff -u expected.out actual.out
    printf '%s.owo:%s\n' "$case_name" "$expected" >expected.err
    diff -u expected.err actual.err
}

build_error() {
    case_name=$1
    expected=$2
    cat > "$case_name.owo"
    check_status 1 "$compiler" build "$case_name.owo"
    diff -u /dev/null actual.out
    printf '%s.owo:%s\n' "$case_name" "$expected" >expected.err
    diff -u expected.err actual.err
    test ! -e "$case_name"
}

success data $'42\n3.14\nHello, world!\nAlice\n2\nriu\nphake\nNVM BUT\n' < "$examples/data.owo"
success arithmetic $'45\n39\n126\n14.0\n' < "$examples/arithmetic.owo"

success numbers $'3.0\n22\n1000000000000000000000000000000\nhaha!\nha\n\n-1.5\nriu\nphake\nriu\nriu\nphake\n' <<'OWO'
scream out loud (8 minuz 2 pluz 3 muwipwy 2) dividid 4! owo
scream out loud 7 muwipwy 4 minuz 4 minuz 2! owo
scream out loud 999999999999999999999999999999 pluz 1! owo
scream out loud "ha" muwipwy 2 pluz "!"! owo
scream out loud riu muwipwy "ha"! owo
scream out loud "ha" muwipwy -2! owo
scream out loud -2 pluz .5! owo
scream out loud 2 less than 3! owo
scream out loud 2 literally same fr fr 3! owo
scream out loud -2.0 literally same fr fr -2! owo
scream out loud "abc" less than "b"! owo
scream out loud 9007199254740993 literally same fr fr 9007199254740992.0! owo
OWO

success truth $'empty\ntrue\n' <<'OWO'
Iz 0? scream out loud "zero"! owo plz
Iz -0.0? scream out loud "decimal"! owo plz
Iz ""? scream out loud "text"! owo plz
Iz []? scream out loud "array"! owo plz
Iz {}? scream out loud "object"! owo plz
Iz phake? scream out loud "phake"! owo
aww nooo, then scream out loud "empty"! owo plz
Iz [phake]? scream out loud "true"! owo plz
OWO

runtime_error incompatible '1:19: incompatible operands for minuz' <<'OWO'
scream out loud 1 minuz "a"! owo
OWO

runtime_error zero_divisor '2:20: division by zero' <<'OWO'
NVM BUT: use a float zero
scream out loud 10 dividid -0.0! owo
OWO

runtime_error integer_zero_divisor '1:19: division by zero' <<'OWO'
scream out loud 3 dividid 0! owo
OWO

runtime_error invalid_repeat '1:21: incompatible operands for muwipwy' <<'OWO'
scream out loud "a" muwipwy 1.5! owo
OWO

runtime_error incomparable '1:19: incompatible operands for less than' <<'OWO'
scream out loud 1 less than "1"! owo
OWO

success aliasing $'Bo\n42\n7\n9\nriu\nphake\n' <<'OWO'
a itz [{name: "Alice"}, 2]! owo
b itz a! owo
b[0]["name"] itz "Bo"! owo
b[0]["age"] itz 42! owo
b[-1] itz 7! owo
scream out loud a[0]["name"]! owo
scream out loud a[0]["age"]! owo
scream out loud a[1]! owo
scream out loud [9][-1]! owo
scream out loud a literally same fr fr [{age: 42, name: "Bo"}, 7]! owo
scream out loud a literally same fr fr [{age: 42, name: "Bo"}, 8]! owo
OWO

success cycles $'[[...], 1]\n{"self": {...}}\nriu\nphake\nriu\n[[0], [0]]\n' <<'OWO'
a itz [0, 1]! owo
a[0] itz a! owo
b itz [0, 1]! owo
b[0] itz b! owo
x itz {}! owo
x["self"] itz x! owo
y itz {}! owo
y["self"] itz y! owo
scream out loud a! owo
scream out loud x! owo
scream out loud a literally same fr fr b! owo
b[1] itz 2! owo
scream out loud a literally same fr fr b! owo
scream out loud x literally same fr fr y! owo
child itz [0]! owo
scream out loud [child, child]! owo
OWO

runtime_error missing_key '2:17: object has no key "missing"' <<'OWO'
obj itz {}! owo
scream out loud obj["missing"]! owo
OWO

runtime_error huge_index '1:17: array index out of range' <<'OWO'
scream out loud [1][99999999999999999999999999999]! owo
OWO

runtime_error negative_index '2:1: array index out of range' <<'OWO'
a itz [0]! owo
a[-2] itz 1! owo
OWO

runtime_error fractional_index '1:17: array index must be an integer' <<'OWO'
scream out loud [0][0.0]! owo
OWO

runtime_error wrong_key '2:1: object key must be text' <<'OWO'
obj itz {}! owo
obj[1] itz "a"! owo
OWO

runtime_error no_subscript '1:17: only arrays and objects can be indexed' <<'OWO'
scream out loud "abc"[0]! owo
OWO

success bindings $'high\n42\nglobal\nlocal\nglobal\n' <<'OWO'
I haz a score! owo
score itz 0! owo
score itz "high"! owo
Iz riu? answer itz 42! owo plz
Iz phake? scream out loud undefined! owo plz
outer itz "global"! owo
CALL ME use_global ()
    HERE'S UR outer! owo
plz
CALL ME use_local ()
    I haz a outer! owo
    outer itz "local"! owo
    HERE'S UR outer! owo
plz
scream out loud score! owo
scream out loud answer! owo
scream out loud use_global()! owo
scream out loud use_local()! owo
scream out loud outer! owo
OWO

runtime_error uninitialized '2:17: uninitialized name "later"' <<'OWO'
I haz a later! owo
scream out loud later! owo
OWO

runtime_error unknown_read '1:17: uninitialized name "missing"' <<'OWO'
scream out loud missing! owo
OWO

runtime_error shadowed '3:17: uninitialized local name "x"' <<'OWO'
x itz 5! owo
CALL ME shadow ()
scream out loud x! owo
Iz phake? x itz 12! owo plz
plz
shadow()! owo
OWO

build_error duplicate_binding '4:1: duplicate declaration of "x"' <<'OWO'
Iz riu?
I haz a x! owo
aww nooo, then
I haz a x! owo
plz
OWO

success evaluation $'1\n2\n3\n4\n5\n45\n6\n7\n7\n8\n9\n0\n8\n' <<'OWO'
CALL ME mark (n)
    scream out loud n! owo
    HERE'S UR n! owo
plz
CALL ME pair (left, right)
    HERE'S UR left muwipwy 10 pluz right! owo
plz
CALL ME target (items)
    scream out loud 9! owo
    HERE'S UR items! owo
plz
scream out loud mark(1) pluz mark(2)! owo
scream out loud pair(mark(4), mark(5))! owo
items itz [mark(6), {k: mark(7)}]! owo
scream out loud items[1]["k"]! owo
target(items)[mark(0)] itz mark(8)! owo
scream out loud items[0]! owo
OWO

success functions $'15\n' < "$examples/functions.owo"

success function_semantics $'7\nNone\nriu\nphake\n' <<'OWO'
CALL ME change (items)
    items[0] itz 7! owo
    items itz [0]! owo
plz
CALL ME even (n)
    Iz n literally same fr fr 0? HERE'S UR riu! owo plz
    HERE'S UR odd(n minuz 1)! owo
    scream out loud "after return"! owo
plz
CALL ME odd (n)
    Iz n literally same fr fr 0? HERE'S UR phake! owo plz
    HERE'S UR even(n minuz 1)! owo
plz
values itz [1]! owo
result itz change(values)! owo
scream out loud values[0]! owo
scream out loud result! owo
Iz result? scream out loud "None was truthy"! owo plz
scream out loud even(6)! owo
scream out loud odd(6)! owo
OWO

success nested_return $'9\n' <<'OWO'
CALL ME first (values)
    aaa im looping for value in values
        WUT????? value
            OMG itz 0
            OMG NO WAY HERE'S UR value! owo
        plz
    plz
    HERE'S UR -1! owo
plz
scream out loud first([0, 9, 3])! owo
OWO

runtime_error arity '4:17: f expects 1 arguments, got 0' <<'OWO'
CALL ME f (x) HERE'S UR x! owo plz


scream out loud f()! owo
OWO

runtime_error unknown_call '1:1: unknown function "missing"' <<'OWO'
missing()! owo
OWO

build_error duplicate_parameter '1:15: duplicate declaration of "x"' <<'OWO'
CALL ME f (x, x) plz
OWO

build_error duplicate_function '2:9: duplicate function "f"' <<'OWO'
CALL ME f () plz
CALL ME f () plz
OWO

build_error outside_return '1:1: return outside a function' <<'OWO'
HERE'S UR 2! owo
OWO

success control $'2\n4\n6\nThe counter reached 10\nThe number is 2\n' < "$examples/control.owo"

success loop_edges $'4\n[1, 2]\n4\n3\n[1, 3]\n' <<'OWO'
items itz [1, 2]! owo
aaa im looping for n in items
    n itz n muwipwy 2! owo
plz
scream out loud n! owo
scream out loud items! owo
aaa im looping for n in []
    scream out loud "empty array"! owo
plz
im in a loop omg while phake
    scream out loud "false condition"! owo
plz
scream out loud n! owo
aaa im looping for n in items
    items[1] itz 3! owo
plz
scream out loud n! owo
scream out loud items! owo
OWO

runtime_error loop_type '1:25: for loop requires an array' <<'OWO'
aaa im looping for n in "array"
plz
OWO

success switch_edges $'2\n1\n2\nfirst\ndefault\n4\n' <<'OWO'
CALL ME mark (value)
    scream out loud value! owo
    HERE'S UR value! owo
plz
WUT????? mark(2)
    OMG itz mark(1) scream out loud "wrong"! owo
    OMG itz mark(2) scream out loud "first"! owo
    OMG itz mark(2) scream out loud "second"! owo
    OMG NO WAY scream out loud "wrong default"! owo
plz
WUT????? 3
    OMG itz 2 scream out loud "wrong"! owo
    OMG NO WAY scream out loud "default"! owo
plz
WUT????? 3
    OMG itz 2 scream out loud "wrong"! owo
plz
scream out loud 4! owo
OWO

success input $'005\n5\n' $'005\r\n' < "$examples/input.owo"

success line_endings $'first\n\nthird\nlast\n' $'first\r\n\rthird\nlast' <<'OWO'
GIMME first! owo
GIMME second! owo
GIMME third! owo
GIMME fourth! owo
scream out loud first! owo
scream out loud second! owo
scream out loud third! owo
scream out loud fourth! owo
OWO

success conversion $'-4\n2\n0\n10000000000000000000000000001\n' <<'OWO'
scream out loud int("-0004")! owo
scream out loud int("+002")! owo
scream out loud int("-0")! owo
scream out loud int("10000000000000000000000000001")! owo
OWO

for value in '0xff' '1.5' '1_000' ' 5' '5 ' '+' ''; do
    runtime_error bad_integer '2:17: int expects a signed decimal integer string' "$value"$'\n' <<'OWO'
GIMME text! owo
scream out loud int(text)! owo
OWO
done

runtime_error integer_type '1:17: int expects a signed decimal integer string' <<'OWO'
scream out loud int(5)! owo
OWO

runtime_error integer_arity '1:17: int expects 1 arguments, got 2' <<'OWO'
scream out loud int("3", "4")! owo
OWO

runtime_error eof '2:1: end of input' $'only one line\n' <<'OWO'
GIMME first! owo
GIMME second! owo
OWO

for input in 0 1 5; do
    case "$input" in
        0|1) expected=$'1\n' ;;
        5) expected=$'120\n' ;;
    esac
    success "factorial_$input" "$expected" "$input"$'\n' < "$examples/factorial.owo"
done

success concurrency_example $'30\n400\n' < "$examples/concurrency.owo"

success spawn_waits_and_captures $'1\n2\n3\n60\n' <<'OWO'
CALL ME mark (n)
    scream out loud n! owo
    HERE'S UR n! owo
plz
CALL ME emit (ch, v)
    send(ch, v)! owo
plz
ch itz chan(3)! owo
aaa im looping for i in [1, 2, 3]
    YEET emit(ch, mark(i) muwipwy 10)! owo
plz
total itz 0! owo
aaa im looping for _k in [1, 2, 3]
    total itz total pluz recv(ch)! owo
plz
scream out loud total! owo
OWO

success buffered_close_drain $'a\nb\nNone\nriu\nphake\nriu\n<channel>\n' <<'OWO'
ch itz chan(2)! owo
send(ch, "a")! owo
send(ch, "b")! owo
close(ch)! owo
scream out loud recv(ch)! owo
scream out loud recv(ch)! owo
scream out loud recv(ch)! owo
scream out loud ch literally same fr fr ch! owo
scream out loud ch literally same fr fr chan()! owo
Iz ch? scream out loud "riu"! owo plz
scream out loud ch! owo
OWO

success close_wakes_receivers $'None\nNone\n' <<'OWO'
CALL ME waiter (ch, out)
    send(out, recv(ch))! owo
plz
ch itz chan()! owo
out itz chan(2)! owo
YEET waiter(ch, out)! owo
YEET waiter(ch, out)! owo
close(ch)! owo
scream out loud recv(out)! owo
scream out loud recv(out)! owo
OWO

success cooperative_fairness $'done\n' <<'OWO'
CALL ME spin (ch, id)
    i itz 0! owo
    im in a loop omg while i less than 200
        i itz i pluz 1! owo
    plz
    send(ch, id)! owo
plz
ch itz chan(2)! owo
YEET spin(ch, 1)! owo
YEET spin(ch, 2)! owo
total itz recv(ch) pluz recv(ch)! owo
Iz total literally same fr fr 3?
    scream out loud "done"! owo
plz
OWO

success fanout_fanin $'55\n' <<'OWO'
CALL ME square (n, out)
    send(out, n muwipwy n)! owo
plz
out itz chan()! owo
i itz 1! owo
im in a loop omg while i less than 6
    YEET square(i, out)! owo
    i itz i pluz 1! owo
plz
total itz 0! owo
j itz 0! owo
im in a loop omg while j less than 5
    total itz total pluz recv(out)! owo
    j itz j pluz 1! owo
plz
scream out loud total! owo
OWO

success return_after_recv $'42\n' <<'OWO'
CALL ME sender (ch)
    send(ch, 42)! owo
plz
CALL ME fetch (ch)
    v itz recv(ch)! owo
    HERE'S UR v! owo
    scream out loud "unreachable"! owo
plz
ch itz chan()! owo
YEET sender(ch)! owo
scream out loud fetch(ch)! owo
OWO

runtime_error deadlock_recv '2:17: deadlock: all goroutines are asleep' <<'OWO'
ch itz chan()! owo
scream out loud recv(ch)! owo
OWO

runtime_error deadlock_send '2:1: deadlock: all goroutines are asleep' <<'OWO'
ch itz chan()! owo
send(ch, 1)! owo
OWO

runtime_error deadlock_child '2:5: deadlock: all goroutines are asleep' <<'OWO'
CALL ME block_forever (ch)
    recv(ch)! owo
plz
ch itz chan()! owo
YEET block_forever(ch)! owo
OWO

runtime_error send_closed '3:1: send on closed channel' <<'OWO'
ch itz chan()! owo
close(ch)! owo
send(ch, 1)! owo
OWO

runtime_error double_close '3:1: close of closed channel' <<'OWO'
ch itz chan()! owo
close(ch)! owo
close(ch)! owo
OWO

runtime_error send_woken_by_close '2:5: send on closed channel' <<'OWO'
CALL ME blocked_send (ch)
    send(ch, 1)! owo
plz
CALL ME closer (ch)
    close(ch)! owo
plz
ch itz chan()! owo
YEET blocked_send(ch)! owo
YEET closer(ch)! owo
OWO

runtime_error goroutine_error '2:23: division by zero' <<'OWO'
CALL ME boom ()
    scream out loud 1 dividid 0! owo
plz
YEET boom()! owo
OWO

runtime_error spawn_unknown '1:6: unknown function "nope"' <<'OWO'
YEET nope()! owo
OWO

runtime_error bad_chan_cap '1:8: chan capacity must be a non-negative integer' <<'OWO'
ch itz chan(-1)! owo
OWO

runtime_error send_non_chan '1:1: send expects a channel' <<'OWO'
send(1, 2)! owo
OWO

runtime_error recv_non_chan '1:1: recv expects a channel' <<'OWO'
recv(1)! owo
OWO

runtime_error close_non_chan '1:1: close expects a channel' <<'OWO'
close(1)! owo
OWO

build_error shadow_chan '1:9: duplicate function "chan"' <<'OWO'
CALL ME chan () plz
OWO

success parallel_objects $'0\n1\n2\n3\n' <<'OWO'
CALL ME fill (obj, prefix, done_ch)
    i itz 0! owo
    im in a loop omg while i less than 50
        key itz prefix! owo
        obj[key] itz i! owo
        i itz i pluz 1! owo
    plz
    send(done_ch, 1)! owo
plz
shared itz {}! owo
done_ch itz chan(4)! owo
YEET fill(shared, "a", done_ch)! owo
YEET fill(shared, "b", done_ch)! owo
YEET fill(shared, "c", done_ch)! owo
YEET fill(shared, "d", done_ch)! owo
aaa im looping for _k in [1, 2, 3, 4]
    recv(done_ch)! owo
plz
Iz shared["a"] literally same fr fr 49? scream out loud 0! owo plz
Iz shared["b"] literally same fr fr 49? scream out loud 1! owo plz
Iz shared["c"] literally same fr fr 49? scream out loud 2! owo plz
Iz shared["d"] literally same fr fr 49? scream out loud 3! owo plz
OWO

OWO_PROCS=1 success single_proc_concurrency $'30\n400\n' < "$examples/concurrency.owo"
OWO_PROCS=4 success multi_proc_concurrency $'30\n400\n' < "$examples/concurrency.owo"

success mutex_counter $'400\n<mutex>\nriu\nphake\nriu\n' <<'OWO'
CALL ME bump (m, done_ch)
    MR WORLDWIDE counter! owo
    i itz 0! owo
    im in a loop omg while i less than 100
        lock(m)! owo
        counter itz counter pluz 1! owo
        unlock(m)! owo
        i itz i pluz 1! owo
    plz
    send(done_ch, 1)! owo
plz
m itz mutex()! owo
counter itz 0! owo
done_ch itz chan(4)! owo
YEET bump(m, done_ch)! owo
YEET bump(m, done_ch)! owo
YEET bump(m, done_ch)! owo
YEET bump(m, done_ch)! owo
aaa im looping for _k in [1, 2, 3, 4]
    recv(done_ch)! owo
plz
scream out loud counter! owo
scream out loud m! owo
scream out loud m literally same fr fr m! owo
scream out loud m literally same fr fr mutex()! owo
Iz m? scream out loud "riu"! owo plz
OWO

success mr_worldwide_init $'42\n' <<'OWO'
CALL ME init ()
    MR WORLDWIDE g! owo
    g itz 42! owo
plz
init()! owo
scream out loud g! owo
OWO

build_error global_top_level '1:1: MR WORLDWIDE is only valid inside a function' <<'OWO'
MR WORLDWIDE x! owo
OWO

build_error global_and_declare '2:5: "x" cannot be both local and global' <<'OWO'
CALL ME f ()
    MR WORLDWIDE x! owo
    I haz a x! owo
plz
OWO

build_error global_and_param '2:5: "x" cannot be both local and global' <<'OWO'
CALL ME f (x)
    MR WORLDWIDE x! owo
plz
OWO

runtime_error unlock_unlocked '2:1: unlock of unlocked mutex' <<'OWO'
m itz mutex()! owo
unlock(m)! owo
OWO

runtime_error mutex_deadlock '3:1: deadlock: all goroutines are asleep' <<'OWO'
m itz mutex()! owo
lock(m)! owo
lock(m)! owo
OWO

runtime_error lock_non_mutex '1:1: lock expects a mutex' <<'OWO'
lock(1)! owo
OWO

runtime_error unlock_non_mutex '1:1: unlock expects a mutex' <<'OWO'
unlock(1)! owo
OWO

build_error shadow_mutex '1:9: duplicate function "mutex"' <<'OWO'
CALL ME mutex () plz
OWO
