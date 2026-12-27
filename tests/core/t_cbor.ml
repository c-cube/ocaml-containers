include (val Containers_testlib.make ~__FILE__ ())
module Cbor = Containers_cbor

let gen_c : Cbor.t Q.Gen.t =
  let open Q.Gen in
  sized @@ fix
  @@ fun self size ->
  let recurse = self (size - 1) in
  let base =
    [
      1, return `Null;
      1, return `Undefined;
      ( 3,
        let+ x = int >|= Int64.of_int in
        `Int x );
      ( 1,
        let+ b = bool in
        `Bool b );
      ( 1,
        let+ x = 0 -- 19 in
        `Simple x );
      ( 1,
        let+ x = 26 -- 127 in
        `Simple x );
      ( 1,
        let+ f = float in
        `Float f );
      ( 2,
        let* n = oneof_weighted [ 20, 0 -- 150; 1, 151 -- 100_000 ] in
        let+ s = string_size ~gen:printable (return n) in
        `Text s );
      ( 2,
        let* n = oneof_weighted [ 20, 0 -- 150; 1, 151 -- 100_000 ] in
        let+ s = string_size ~gen:char (return n) in
        `Bytes s );
    ]
  in
  let g_base = oneof_weighted base in
  let rec_ =
    [
      ( 2,
        let+ l =
          if size > 10 then
            list_size (0 -- 1024) g_base
          else
            list_size (0 -- 10) recurse
        in
        `Array l );
      ( 2,
        let+ l =
          if size > 10 then
            list_size (0 -- 1024) (pair g_base g_base)
          else
            list_size (0 -- 5) (pair g_base recurse)
        in
        `Map l );
      ( 1,
        let+ i = 0 -- 1024 and+ sub = self (size - 1) in
        `Tag (i, sub) );
    ]
  in
  oneof_weighted
    (if size > 0 then
       base @ rec_
     else
       base)

let rec shrink (c : Cbor.t) : Cbor.t Q.Iter.t =
  let open Q.Iter in
  match c with
  | `Null | `Undefined | `Bool false -> empty
  | `Bool true -> return (`Bool false)
  | `Simple i ->
    let+ i = Q.Shrink.int i in
    `Simple i
  | `Int i ->
    let+ i = Q.Shrink.int (Int64.to_int i) in
    `Int (Int64.of_int i)
  | `Tag (t, i) ->
    let+ i = shrink i in
    `Tag (t, i)
  | `Float _ -> empty
  | `Array l ->
    let+ l = Q.Shrink.list ~shrink l in
    `Array l
  | `Map l ->
    let shrink_pair (a, b) =
      (let+ a = shrink a in
       a, b)
      <+> let+ b = shrink b in
          a, b
    in
    let+ l = Q.Shrink.list ~shrink:shrink_pair l in
    `Map l
  | `Text s ->
    let+ s = Q.Shrink.string s in
    `Text s
  | `Bytes s ->
    let+ s = Q.Shrink.string s in
    `Bytes s

let arb = Q.make ~shrink ~print:Cbor.to_string_diagnostic gen_c

let rec eq_c c c' =
  match c, c' with
  | `Null, `Null | `Undefined, `Undefined -> true
  | `Simple i, `Simple i' -> Int.equal i i'
  | `Bool b, `Bool b' -> Bool.equal b b'
  | `Int i, `Int i' -> Int64.equal i i'
  | `Float f, `Float f' -> Float.equal f f'
  | `Bytes s, `Bytes s' -> String.equal s s'
  | `Text t, `Text t' -> String.equal t t'
  | `Array a, `Array a' -> CCList.equal eq_c a a'
  | `Map m, `Map m' ->
    CCList.equal (fun (t0, t1) (t0', t1') -> eq_c t0 t0' && eq_c t1 t1') m m'
  | `Tag (i, t), `Tag (i', t') -> Int.equal i i' && eq_c t t'
  | _ -> false
;;

t ~name:"decode truncated input" @@ fun () ->
List.for_all
  (fun s ->
    match Cbor.decode s with
    | Error _ -> true
    | Ok _ -> false)
  [ ""; "\x18"; "\x19\x00"; "\x9f"; "\x7f" ]
;;

t ~name:"decode ignores trailing bytes" @@ fun () ->
match Cbor.decode "\x01\x02" with
| Ok (`Int 1L) -> true
| Ok _ | Error _ -> false
;;

t ~name:"decode 4-byte unsigned arguments" @@ fun () ->
List.for_all
  (fun (s, n) ->
    match Cbor.decode s with
    | Ok (`Int m) -> Int64.equal m n
    | Ok _ | Error _ -> false)
  [
    "\x1a\x7f\xff\xff\xff", 2147483647L;
    "\x1a\x80\x00\x00\x00", 2147483648L;
    "\x1a\xb2\xd0\x5e\x00", 3_000_000_000L;
    "\x1a\xff\xff\xff\xff", 4294967295L;
    "\x3a\x7f\xff\xff\xff", -2147483648L;
    "\x3a\x80\x00\x00\x00", -2147483649L;
    "\x3a\xff\xff\xff\xff", -4294967296L;
  ]
;;

t ~name:"roundtrip of ints around the 32-bit boundaries" @@ fun () ->
List.for_all
  (fun n ->
    let value = `Int n in
    let s = Cbor.encode value in
    eq_c value (Cbor.decode_exn s)
    &&
    match Cbor.decode s with
    | Ok v -> eq_c value v
    | Error _ -> false)
  [
    2147483647L;
    2147483648L;
    3_000_000_000L;
    4294967295L;
    4294967296L;
    -2147483648L;
    -2147483649L;
    -3_000_000_000L;
    -4294967296L;
    -4294967297L;
  ]
;;

t ~name:"simple values" @@ fun () ->
List.for_all
  (fun i ->
    let value = `Simple i in
    eq_c value (Cbor.decode_exn (Cbor.encode value)))
  [ 0; 1; 19; 32; 127; 255 ]
;;

t ~name:"simple value bounds" @@ fun () ->
let raises_invalid_argument i =
  try
    ignore (Cbor.encode (`Simple i));
    false
  with Invalid_argument _ -> true
in
List.for_all raises_invalid_argument [ -1; 256; max_int ]
;;

q ~count:1_000 ~long_factor:10 arb @@ fun c ->
let s = Cbor.encode c in
let c' = Cbor.decode_exn s in
if not (eq_c c c') then
  Q.Test.fail_reportf "@[<hv2>roundtrip failed:@ from %a@ to %a@]"
    Cbor.pp_diagnostic c Cbor.pp_diagnostic c';
true
