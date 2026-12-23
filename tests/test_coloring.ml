(* Test file for Coloring.two_color *)

open Graph

(* with marks *)

module G = Pack.Graph

let build n edges =
  let g = G.create () in
  let v = Array.init n G.V.create in
  Array.iter (G.add_vertex g) v;
  List.iter (fun (i, j) -> G.add_edge g v.(i) v.(j)) edges;
  g

let two_colored g =
  G.iter_vertex (fun v ->
      let c = G.Mark.get v in
      assert (c = 1 || c = 2);
      G.iter_succ (fun w -> assert (G.Mark.get w <> c)) g v) g

let test n edges bipartite =
  let g = build n edges in
  match G.Coloring.two_color g with
  | () -> assert bipartite; two_colored g
  | exception Coloring.NoColoring -> assert (not bipartite)

let () =
  test 0 [] true;
  test 1 [] true;
  test 2 [0,1] true;
  test 3 [0,1; 1,2] true;
  test 4 [0,1; 1,2; 2,3; 3,0] true;
  test 5 [0,1; 2,3] true;
  test 3 [0,1; 1,2; 2,0] false;
  test 5 [0,1; 1,2; 2,3; 3,4; 4,0] false;
  test 1 [0,0] false

(* without marks *)

module P = Persistent.Graph.Concrete(struct
  type t = int
  let compare = compare
  let hash = Hashtbl.hash
  let equal = (=)
end)

module C = Coloring.Make(P)

let test n edges bipartite =
  let g = List.fold_left (fun g (i, j) -> P.add_edge g i j)
      (List.fold_left P.add_vertex P.empty (List.init n Fun.id)) edges in
  match C.two_color g with
  | h ->
    assert bipartite;
    P.iter_vertex (fun v ->
        let c = C.H.find h v in
        assert (c = 1 || c = 2);
        P.iter_succ (fun w -> assert (C.H.find h w <> c)) g v) g
  | exception Coloring.NoColoring -> assert (not bipartite)

let () =
  test 2 [0,1] true;
  test 4 [0,1; 1,2; 2,3; 3,0] true;
  test 5 [0,1; 2,3] true;
  test 3 [0,1; 1,2; 2,0] false
