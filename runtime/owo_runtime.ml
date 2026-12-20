open Core

module Container_id = struct
  include Int

  let next = Stdlib.Atomic.make 0
  let create () = Stdlib.Atomic.fetch_and_add next 1
end

module Container_pair = struct
  type t = Container_id.t * Container_id.t [@@deriving compare, hash, sexp_of]
end

let with_mutex mutex f =
  Stdlib.Mutex.lock mutex;
  Exn.protect ~finally:(fun () -> Stdlib.Mutex.unlock mutex) ~f

type send_outcome = Sent | Send_closed
type recv_outcome = Received of value | Closed

and sender = {
  value : value;
  resume : send_outcome -> unit;
}

and receiver = {
  resume : recv_outcome -> unit;
}

and channel = {
  mutex : Stdlib.Mutex.t;
  capacity : int;
  buffer : value Queue.t;
  senders : sender Queue.t;
  receivers : receiver Queue.t;
  mutable closed : bool;
}

and owo_mutex = {
  guard : Stdlib.Mutex.t;
  mutable locked : bool;
  waiters : (unit -> unit) Queue.t;
}

and owo_object = {
  lock : Stdlib.Mutex.t;
  fields : value String.Table.t;
}

and value =
  | Integer of Z.t
  | Decimal of float
  | Text of string
  | Boolean of bool
  | Array of Container_id.t * value array
  | Object of Container_id.t * owo_object
  | Channel of Container_id.t * channel
  | Mutex of Container_id.t * owo_mutex
  | None_value
  | Unbound

exception Error of string * string
exception Return of value

type _ Stdlib.Effect.t +=
  | Spawn : (unit -> unit) -> unit Stdlib.Effect.t
  | Yield : unit Stdlib.Effect.t
  | Send : string * channel * value -> unit Stdlib.Effect.t
  | Recv : string * channel -> value Stdlib.Effect.t
  | Close : string * channel -> unit Stdlib.Effect.t
  | Lock : string * owo_mutex -> unit Stdlib.Effect.t
  | Unlock : string * owo_mutex -> unit Stdlib.Effect.t

let fail location message = raise (Error (location, message))

let scheduler_active_key = Stdlib.Domain.DLS.new_key (fun () -> false)
let yield_quantum = 64
let yield_budget_key = Stdlib.Domain.DLS.new_key (fun () -> yield_quantum)
let blocking_io = Stdlib.Atomic.make 0

let scheduler_active () = Stdlib.Domain.DLS.get scheduler_active_key

let configured_domains () =
  match Stdlib.Sys.getenv_opt "OWO_PROCS" with
  | Some text ->
      (match Int.of_string_opt (String.strip text) with
      | Some count when count >= 1 -> count
      | _ -> Stdlib.Domain.recommended_domain_count ())
  | None -> Stdlib.Domain.recommended_domain_count ()

let safepoint () =
  if scheduler_active () then (
    let budget = Stdlib.Domain.DLS.get yield_budget_key - 1 in
    if budget <= 0 then (
      Stdlib.Domain.DLS.set yield_budget_key yield_quantum;
      Stdlib.Effect.perform Yield)
    else
      Stdlib.Domain.DLS.set yield_budget_key budget)

let spawn thunk =
  if scheduler_active () then Stdlib.Effect.perform (Spawn thunk)
  else thunk ()

let run_exn main =
  let max_domains = configured_domains () in
  let sched_mutex = Stdlib.Mutex.create () in
  let sched_cond = Stdlib.Condition.create () in
  let ready : (unit -> unit) Queue.t = Queue.create () in
  let workers : unit Stdlib.Domain.t list ref = ref [] in
  let live = ref 1 in
  let parked = ref 0 in
  let active_workers = ref 1 in
  let stopping = ref false in
  let last_wait_location = ref "<program>" in
  let failure : exn option ref = ref None in
  let finish_fiber () =
    with_mutex sched_mutex (fun () ->
        decr live;
        if !live = 0 then (
          stopping := true;
          Stdlib.Condition.broadcast sched_cond))
  in
  let record_failure exn =
    with_mutex sched_mutex (fun () ->
        decr live;
        if Option.is_none !failure then failure := Some exn;
        stopping := true;
        Stdlib.Condition.broadcast sched_cond)
  in
  let set_last_wait loc =
    with_mutex sched_mutex (fun () -> last_wait_location := loc)
  in
  let enqueue_many tasks =
    with_mutex sched_mutex (fun () ->
        List.iter tasks ~f:(fun task -> Queue.enqueue ready task);
        Stdlib.Condition.broadcast sched_cond)
  in
  let enqueue_one task =
    with_mutex sched_mutex (fun () ->
        Queue.enqueue ready task;
        Stdlib.Condition.signal sched_cond)
  in
  let dequeue_or_wait () =
    with_mutex sched_mutex (fun () ->
        let rec wait () =
          if !stopping || Option.is_some !failure then None
          else if not (Queue.is_empty ready) then Some (Queue.dequeue_exn ready)
          else if !live = 0 then (
            stopping := true;
            Stdlib.Condition.broadcast sched_cond;
            None)
          else if !parked + 1 = !active_workers && Stdlib.Atomic.get blocking_io = 0 then (
            failure := Some (Error (!last_wait_location, "deadlock: all goroutines are asleep"));
            stopping := true;
            Stdlib.Condition.broadcast sched_cond;
            None)
          else (
            incr parked;
            Stdlib.Condition.wait sched_cond sched_mutex;
            decr parked;
            wait ())
        in
        wait ())
  in
  let worker_loop () =
    Stdlib.Domain.DLS.set scheduler_active_key true;
    Stdlib.Domain.DLS.set yield_budget_key yield_quantum;
    let rec next_task () =
      match dequeue_or_wait () with
      | None -> ()
      | Some task ->
          Stdlib.Domain.DLS.set yield_budget_key yield_quantum;
          task ();
          next_task ()
    in
    next_task ()
  in
  let rec start thunk =
    let open Stdlib.Effect.Deep in
    match_with thunk ()
      {
        retc = finish_fiber;
        exnc = record_failure;
        effc =
          (fun (type a) (eff : a Stdlib.Effect.t) ->
            match eff with
            | Spawn child ->
                Some (fun (k : (a, unit) continuation) ->
                  with_mutex sched_mutex (fun () ->
                      incr live;
                      Queue.enqueue ready (fun () -> start child);
                      Queue.enqueue ready (fun () -> continue k ());
                      if not !stopping && !active_workers < max_domains then (
                        incr active_workers;
                        try
                          let worker = Stdlib.Domain.spawn worker_loop in
                          workers := worker :: !workers
                        with exn ->
                          decr active_workers;
                          if Option.is_none !failure then failure := Some exn;
                          stopping := true);
                      Stdlib.Condition.broadcast sched_cond))
            | Yield ->
                Some (fun (k : (a, unit) continuation) ->
                  enqueue_one (fun () -> continue k ()))
            | Send (loc, ch, value) ->
                Some (fun (k : (a, unit) continuation) ->
                  let to_wake =
                    with_mutex ch.mutex (fun () ->
                        if ch.closed then
                          [ (fun () -> discontinue k (Error (loc, "send on closed channel"))) ]
                        else if not (Queue.is_empty ch.receivers) then (
                          let receiver = Queue.dequeue_exn ch.receivers in
                          [ (fun () -> receiver.resume (Received value));
                            (fun () -> continue k ()) ])
                        else if Queue.length ch.buffer < ch.capacity then (
                          Queue.enqueue ch.buffer value;
                          [ (fun () -> continue k ()) ])
                        else (
                          Queue.enqueue ch.senders
                            {
                              value;
                              resume =
                                (function
                                | Sent -> continue k ()
                                | Send_closed ->
                                    discontinue k (Error (loc, "send on closed channel")));
                            };
                          []))
                  in
                  if List.is_empty to_wake then set_last_wait loc
                  else enqueue_many to_wake)
            | Recv (loc, ch) ->
                Some (fun (k : (a, unit) continuation) ->
                  let to_wake =
                    with_mutex ch.mutex (fun () ->
                        if not (Queue.is_empty ch.buffer) then (
                          let value = Queue.dequeue_exn ch.buffer in
                          let sender_wake =
                            if not (Queue.is_empty ch.senders) then (
                              let sender = Queue.dequeue_exn ch.senders in
                              Queue.enqueue ch.buffer sender.value;
                              [ (fun () -> sender.resume Sent) ])
                            else []
                          in
                          sender_wake @ [ (fun () -> continue k value) ])
                        else if not (Queue.is_empty ch.senders) then (
                          let sender = Queue.dequeue_exn ch.senders in
                          [ (fun () -> sender.resume Sent);
                            (fun () -> continue k sender.value) ])
                        else if ch.closed then
                          [ (fun () -> continue k None_value) ]
                        else (
                          Queue.enqueue ch.receivers
                            {
                              resume =
                                (function
                                | Received value -> continue k value
                                | Closed -> continue k None_value);
                            };
                          []))
                  in
                  if List.is_empty to_wake then set_last_wait loc
                  else enqueue_many to_wake)
            | Close (loc, ch) ->
                Some (fun (k : (a, unit) continuation) ->
                  let to_wake =
                    with_mutex ch.mutex (fun () ->
                        if ch.closed then
                          [ (fun () -> discontinue k (Error (loc, "close of closed channel"))) ]
                        else (
                          ch.closed <- true;
                          let woken = ref [ (fun () -> continue k ()) ] in
                          while not (Queue.is_empty ch.receivers) do
                            let receiver = Queue.dequeue_exn ch.receivers in
                            woken := (fun () -> receiver.resume Closed) :: !woken
                          done;
                          while not (Queue.is_empty ch.senders) do
                            let sender = Queue.dequeue_exn ch.senders in
                            woken := (fun () -> sender.resume Send_closed) :: !woken
                          done;
                          List.rev !woken))
                  in
                  enqueue_many to_wake)
            | Lock (loc, m) ->
                Some (fun (k : (a, unit) continuation) ->
                  let to_wake =
                    with_mutex m.guard (fun () ->
                        if not m.locked then (
                          m.locked <- true;
                          [ (fun () -> continue k ()) ])
                        else (
                          Queue.enqueue m.waiters (fun () -> continue k ());
                          []))
                  in
                  if List.is_empty to_wake then set_last_wait loc
                  else enqueue_many to_wake)
            | Unlock (loc, m) ->
                Some (fun (k : (a, unit) continuation) ->
                  let to_wake =
                    with_mutex m.guard (fun () ->
                        if not m.locked then
                          [ (fun () -> discontinue k (Error (loc, "unlock of unlocked mutex"))) ]
                        else if not (Queue.is_empty m.waiters) then
                          [ Queue.dequeue_exn m.waiters; (fun () -> continue k ()) ]
                        else (
                          m.locked <- false;
                          [ (fun () -> continue k ()) ]))
                  in
                  enqueue_many to_wake)
            | _ -> None);
      }
  in
  let previous_active = Stdlib.Domain.DLS.get scheduler_active_key in
  let previous_budget = Stdlib.Domain.DLS.get yield_budget_key in
  Exn.protect
    ~finally:(fun () ->
      let to_join =
        with_mutex sched_mutex (fun () ->
            stopping := true;
            Stdlib.Condition.broadcast sched_cond;
            let list = !workers in
            workers := [];
            list)
      in
      List.iter to_join ~f:Stdlib.Domain.join;
      Stdlib.Domain.DLS.set scheduler_active_key previous_active;
      Stdlib.Domain.DLS.set yield_budget_key previous_budget)
    ~f:(fun () ->
      Queue.enqueue ready (fun () -> start main);
      worker_loop ());
  match !failure with
  | Some exn -> raise exn
  | None -> ()

let run main =
  try run_exn main with
  | Error (location, message) ->
      Printf.eprintf "%s: %s\n" location message;
      exit 1

let integer text = Integer (Z.of_string text)
let decimal text = Decimal (Float.of_string text)

let truth = function
  | Boolean value -> value
  | Integer value -> not (Z.equal value Z.zero)
  | Decimal value -> Float.(value <> 0.)
  | Text value -> not (String.is_empty value)
  | Array (_, values) -> Array.length values <> 0
  | Object (_, obj) -> with_mutex obj.lock (fun () -> Hashtbl.length obj.fields <> 0)
  | Channel _ | Mutex _ -> true
  | None_value | Unbound -> false

let number = function
  | Integer value -> Some (`Integer value)
  | Boolean value -> Some (`Integer (if value then Z.one else Z.zero))
  | Decimal value -> Some (`Decimal value)
  | _ -> None

let as_float = function
  | `Integer value -> Z.to_float value
  | `Decimal value -> value

let compare_integer_float integer decimal =
  if Float.is_nan decimal then None
  else if Float.equal decimal Float.infinity then Some (-1)
  else if Float.equal decimal Float.neg_infinity then Some 1
  else
    let floor = Float.round_down decimal in
    let order = Z.compare integer (Z.of_float floor) in
    Some (if order = 0 && Float.(decimal <> floor) then -1 else order)

let compare_numbers left right =
  match left, right with
  | `Integer left, `Integer right -> Some (Z.compare left right)
  | `Integer left, `Decimal right -> compare_integer_float left right
  | `Decimal left, `Integer right -> Option.map (compare_integer_float right left) ~f:Int.neg
  | `Decimal left, `Decimal right ->
      if Float.is_nan left || Float.is_nan right then None
      else Some (Float.compare left right)

let equal left right =
  let visited = lazy (Hash_set.create (module Container_pair)) in
  let visit left right compare_elements =
    let visited = Lazy.force visited in
    let pair = (left, right) in
    if Hash_set.mem visited pair then true
    else (
      Hash_set.add visited pair;
      compare_elements ())
  in
  let rec compare left right =
    match left, right with
    | Text a, Text b -> String.equal a b
    | Channel (left_id, _), Channel (right_id, _)
    | Mutex (left_id, _), Mutex (right_id, _) -> Container_id.equal left_id right_id
    | None_value, None_value -> true
    | Array (left_id, a), Array (right_id, b) ->
        Array.length a = Array.length b
        && visit left_id right_id (fun () -> Array.for_all2_exn a b ~f:compare)
    | Object (left_id, a), Object (right_id, b) ->
        let snap_a = with_mutex a.lock (fun () -> Hashtbl.to_alist a.fields) in
        let snap_b = with_mutex b.lock (fun () -> Hashtbl.copy b.fields) in
        List.length snap_a = Hashtbl.length snap_b
        && visit left_id right_id (fun () ->
               List.for_all snap_a ~f:(fun (key, data) ->
                   Option.exists (Hashtbl.find snap_b key) ~f:(compare data)))
    | _ ->
        match number left, number right with
        | Some a, Some b ->
            Option.exists (compare_numbers a b) ~f:(Int.equal 0)
        | _ -> false
  in
  compare left right

let less location left right =
  match left, right with
  | Text a, Text b -> Boolean (String.compare a b < 0)
  | _ ->
      match number left, number right with
      | Some a, Some b ->
          Boolean (Option.exists (compare_numbers a b) ~f:(fun order -> order < 0))
      | _ -> fail location "incompatible operands for less than"

let arithmetic location operator integers decimals left right =
  match number left, number right with
  | Some (`Integer a), Some (`Integer b) -> Integer (integers a b)
  | Some a, Some b -> Decimal (decimals (as_float a) (as_float b))
  | _ -> fail location ("incompatible operands for " ^ operator)

let add location left right =
  match left, right with
  | Text a, Text b ->
      if String.length a > Stdlib.Sys.max_string_length - String.length b then
        fail location "concatenated string is too large";
      Text (a ^ b)
  | _ -> arithmetic location "pluz" Z.add ( +. ) left right

let subtract location left right = arithmetic location "minuz" Z.sub ( -. ) left right

let repeat location text count =
  let length = String.length text in
  if length = 0 || Z.sign count <= 0 then Text ""
  else if Z.compare count (Z.of_int (Stdlib.Sys.max_string_length / length)) > 0 then
    fail location "repeated string is too large"
  else
    let count = Z.to_int count in
    let result = Bytes.create (count * length) in
    for index = 0 to count - 1 do
      Bytes.From_string.blit ~src:text ~src_pos:0 ~dst:result ~dst_pos:(index * length) ~len:length
    done;
    Text (Bytes.unsafe_to_string ~no_mutation_while_string_reachable:result)

let multiply location left right =
  match left, right with
  | Text text, count | count, Text text ->
      (match number count with
      | Some (`Integer count) -> repeat location text count
      | _ -> fail location "incompatible operands for muwipwy")
  | _ -> arithmetic location "muwipwy" Z.mul ( *. ) left right

let divide location left right =
  match number left, number right with
  | Some _, Some (`Integer value) when Z.equal value Z.zero ->
      fail location "division by zero"
  | Some _, Some (`Decimal value) when Float.equal value 0. ->
      fail location "division by zero"
  | Some (`Integer a), Some (`Integer b) -> Decimal (Q.to_float (Q.make a b))
  | Some a, Some b -> Decimal (as_float a /. as_float b)
  | _ -> fail location "incompatible operands for dividid"

let array_of values = Array (Container_id.create (), values)

let object_of entries =
  let fields = String.Table.create ~size:(Array.length entries) () in
  Array.iter entries ~f:(fun (key, data) -> Hashtbl.set fields ~key ~data);
  Object (Container_id.create (), { lock = Stdlib.Mutex.create (); fields })

let array_index location values = function
  | Integer index ->
      let length = Z.of_int (Array.length values) in
      let index = if Z.sign index < 0 then Z.add index length else index in
      if Z.sign index < 0 || Z.compare index length >= 0 then
        fail location "array index out of range";
      Z.to_int index
  | _ -> fail location "array index must be an integer"

let get location container key =
  match container, key with
  | Array (_, values), key -> values.(array_index location values key)
  | Object (_, obj), Text key ->
      (match with_mutex obj.lock (fun () -> Hashtbl.find obj.fields key) with
      | Some value -> value
      | None -> fail location (Printf.sprintf "object has no key %S" key))
  | Object _, _ -> fail location "object key must be text"
  | _ -> fail location "only arrays and objects can be indexed"

let set location container key value =
  match container, key with
  | Array (_, values), key -> values.(array_index location values key) <- value
  | Object (_, obj), Text key ->
      with_mutex obj.lock (fun () -> Hashtbl.set obj.fields ~key ~data:value)
  | Object _, _ -> fail location "object key must be text"
  | _ -> fail location "only arrays and objects can be indexed"

let elements location = function
  | Array (_, values) -> values
  | _ -> fail location "for loop requires an array"

let decimal_text value =
  if Float.is_nan value then "nan"
  else if Float.equal value Float.infinity then "inf"
  else if Float.equal value Float.neg_infinity then "-inf"
  else
    let rec round_trip precision =
      let text = Printf.sprintf "%.*g" precision value in
      if precision = 17 || Float.equal (Float.of_string text) value then (precision, text)
      else round_trip (precision + 1)
    in
    let precision, text = round_trip 1 in
    let fixed text = if String.contains text '.' then text else text ^ ".0" in
    match String.index text 'e' with
    | None -> fixed text
    | Some index ->
        let exponent = Int.of_string (String.drop_prefix text (index + 1)) in
        if exponent >= -4 && exponent < 16 then
          fixed (Printf.sprintf "%.*f" (max 0 (precision - exponent - 1)) value)
        else text

let format value =
  let buffer = Buffer.create 64 in
  let add = Buffer.add_string buffer in
  let container active id opening closing contents =
    if Set.mem active id then add (opening ^ "..." ^ closing)
    else (
      add opening;
      contents (Set.add active id);
      add closing)
  in
  let rec write active nested value =
    match value with
    | Integer number -> add (Z.to_string number)
    | Decimal number -> add (decimal_text number)
    | Text text -> if nested then Printf.bprintf buffer "%S" text else add text
    | Boolean true -> add "riu"
    | Boolean false -> add "phake"
    | None_value -> add "None"
    | Channel _ -> add "<channel>"
    | Mutex _ -> add "<mutex>"
    | Unbound -> assert false
    | Array (id, values) ->
        container active id "[" "]" (fun active ->
            Array.iteri values ~f:(fun index value ->
                if index > 0 then add ", ";
                write active true value))
    | Object (id, obj) ->
        container active id "{" "}" (fun active ->
            with_mutex obj.lock (fun () -> Hashtbl.to_alist obj.fields)
            |> List.sort ~compare:(fun (a, _) (b, _) -> String.compare a b)
            |> List.iteri ~f:(fun index (key, value) ->
                   if index > 0 then add ", ";
                   Printf.bprintf buffer "%S: " key;
                   write active true value))
  in
  write Container_id.Set.empty false value;
  Buffer.contents buffer

let output_mutex = Stdlib.Mutex.create ()

let output location value =
  let line = format value in
  try
    with_mutex output_mutex (fun () ->
        Out_channel.output_lines Out_channel.stdout [line];
        Out_channel.flush Out_channel.stdout)
  with Sys_error message -> fail location message

let frame size = Array.create ~len:size Unbound
let global_frame size = Array.init size ~f:(fun _ -> Stdlib.Atomic.make Unbound)
let global_get frame index = Stdlib.Atomic.get frame.(index)
let global_set frame index value = Stdlib.Atomic.set frame.(index) value

let read location name is_local value =
  match value with
  | Unbound ->
      let scope = if is_local then "local " else "" in
      fail location (Printf.sprintf "uninitialized %sname %S" scope name)
  | value -> value

let check_arity location name expected arguments =
  let actual = Array.length arguments in
  if actual <> expected then
    fail location (Printf.sprintf "%s expects %d arguments, got %d" name expected actual)

let unknown_function location name =
  fail location (Printf.sprintf "unknown function %S" name)

let return value = raise (Return value)

let input_mutex = Stdlib.Mutex.create ()
let swallow_lf = ref false

let input location =
  Stdlib.Atomic.incr blocking_io;
  Exn.protect
    ~finally:(fun () -> Stdlib.Atomic.decr blocking_io)
    ~f:(fun () ->
      with_mutex input_mutex (fun () ->
          let buffer = Buffer.create 32 in
          let read_char () =
            try In_channel.input_char In_channel.stdin with
            | Sys_error message -> fail location message
          in
          let rec read_line = function
            | Some '\n' -> ()
            | Some '\r' -> swallow_lf := true
            | Some character ->
                Buffer.add_char buffer character;
                read_line (read_char ())
            | None ->
                if Buffer.length buffer = 0 then fail location "end of input"
          in
          (* After CR, consume an optional LF on the next read. *)
          let skip_lf = !swallow_lf in
          swallow_lf := false;
          let first =
            match read_char () with
            | Some '\n' when skip_lf -> read_char ()
            | first -> first
          in
          read_line first;
          Text (Buffer.contents buffer)))

let to_integer location = function
  | Text text ->
      let length = String.length text in
      let start = if length > 0 && (Char.equal text.[0] '+' || Char.equal text.[0] '-') then 1 else 0 in
      if start < length && String.for_all (String.drop_prefix text start) ~f:Char.is_digit then
        integer text
      else fail location "int expects a signed decimal integer string"
  | _ -> fail location "int expects a signed decimal integer string"

let builtin_int location arguments =
  check_arity location "int" 1 arguments;
  to_integer location arguments.(0)

let make_channel capacity =
  Channel
    ( Container_id.create (),
      {
        mutex = Stdlib.Mutex.create ();
        capacity;
        buffer = Queue.create ();
        senders = Queue.create ();
        receivers = Queue.create ();
        closed = false;
      } )

let builtin_chan location arguments =
  match Array.length arguments with
  | 0 -> make_channel 0
  | 1 ->
      (match arguments.(0) with
      | Integer value when Z.sign value >= 0 && Z.fits_int value ->
          make_channel (Z.to_int value)
      | _ -> fail location "chan capacity must be a non-negative integer")
  | actual ->
      fail location (Printf.sprintf "chan expects 0 or 1 arguments, got %d" actual)

let as_channel location operation = function
  | Channel (_, ch) -> ch
  | _ -> fail location (operation ^ " expects a channel")

let builtin_send location arguments =
  check_arity location "send" 2 arguments;
  let ch = as_channel location "send" arguments.(0) in
  let value = arguments.(1) in
  if scheduler_active () then Stdlib.Effect.perform (Send (location, ch, value))
  else
    with_mutex ch.mutex (fun () ->
        if ch.closed then fail location "send on closed channel"
        else if Queue.length ch.buffer < ch.capacity then Queue.enqueue ch.buffer value
        else fail location "deadlock: all goroutines are asleep");
  None_value

let builtin_recv location arguments =
  check_arity location "recv" 1 arguments;
  let ch = as_channel location "recv" arguments.(0) in
  if scheduler_active () then Stdlib.Effect.perform (Recv (location, ch))
  else
    with_mutex ch.mutex (fun () ->
        if not (Queue.is_empty ch.buffer) then Queue.dequeue_exn ch.buffer
        else if ch.closed then None_value
        else fail location "deadlock: all goroutines are asleep")

let builtin_close location arguments =
  check_arity location "close" 1 arguments;
  let ch = as_channel location "close" arguments.(0) in
  if scheduler_active () then Stdlib.Effect.perform (Close (location, ch))
  else
    with_mutex ch.mutex (fun () ->
        if ch.closed then fail location "close of closed channel"
        else ch.closed <- true);
  None_value

let builtin_mutex location arguments =
  check_arity location "mutex" 0 arguments;
  Mutex
    ( Container_id.create (),
      {
        guard = Stdlib.Mutex.create ();
        locked = false;
        waiters = Queue.create ();
      } )

let as_mutex location operation = function
  | Mutex (_, m) -> m
  | _ -> fail location (operation ^ " expects a mutex")

let builtin_lock location arguments =
  check_arity location "lock" 1 arguments;
  let m = as_mutex location "lock" arguments.(0) in
  if scheduler_active () then Stdlib.Effect.perform (Lock (location, m))
  else
    with_mutex m.guard (fun () ->
        if m.locked then fail location "deadlock: all goroutines are asleep"
        else m.locked <- true);
  None_value

let builtin_unlock location arguments =
  check_arity location "unlock" 1 arguments;
  let m = as_mutex location "unlock" arguments.(0) in
  if scheduler_active () then Stdlib.Effect.perform (Unlock (location, m))
  else
    with_mutex m.guard (fun () ->
        if not m.locked then fail location "unlock of unlocked mutex"
        else m.locked <- false);
  None_value
