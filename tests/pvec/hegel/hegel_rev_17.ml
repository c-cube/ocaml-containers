
(* Containers_pvec.iteri_rev must pass each element's own index, from n-1 down to 0. *)
let test_iteri_rev_indices_t17_23z9hwdiud7a () =
  let n = 17 in
  let v = Containers_pvec.of_list (List.init n Fun.id) in
  let seen = ref [] in
  Containers_pvec.iteri_rev (fun i x -> seen := (i, x) :: !seen) v;
  let got = List.rev !seen in
  let expected = List.init n (fun k -> (n - 1 - k, n - 1 - k)) in
  if got <> expected then begin
    Printf.printf "iteri_rev on of_list [0..%d] gave:" (n - 1);
    List.iter (fun (i, x) -> Printf.printf " (%d,%d)" i x) got;
    print_newline ();
    exit 1
  end

let () = test_iteri_rev_indices_t17_23z9hwdiud7a ()

