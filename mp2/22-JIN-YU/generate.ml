let generate_instance () =
  print_string "nombre de sommets s : ";
  let s = int_of_string (read_line ()) in
  print_string "degré des sommets d : ";
  let d = int_of_string (read_line ()) in
  print_string "taille de la clique c : ";
  let c = int_of_string (read_line ()) in

  let oc = open_out "output.z3" in

  (* l’ensemble des sommets du graphe est S={s1, ..., s(s)} *)
  Printf.fprintf oc "(declare-datatypes () ((S ";
  List.iter ( fun v -> Printf.fprintf oc "%s" v ) (List.init s (fun i -> Printf.sprintf "s%d " (i + 1)));
  Printf.fprintf oc ")))\n";

  (* le predicat A(si ,sj) est vrai si l’ arete entre les sommets si et sj existe, faux sinon *)
  Printf.fprintf oc "(declare-fun A (S S) Bool)\n";

  (* pas d’aretes qui bouclent *)
  Printf.fprintf oc "(assert (forall ((x S) (y S)) (=> (A x y) (not (= x y)))))\n";

  (* le graphe n’est pas dirige *)
  Printf.fprintf oc "(assert (forall ((x S) (y S)) (=> (A x y) (A y x))))\n";

  (* le degre de chaque sommet est au moins 2 *)
  Printf.fprintf oc "(assert (forall ((x S)) (exists (";
  List.iter ( fun v -> Printf.fprintf oc "%s" v ) (List.init d (fun i -> Printf.sprintf "(x%d S) " (i + 1)));  (* (x1 S), (x2 S), ..., (xd S) *)
  Printf.fprintf oc  ") (and ";
  List.iter ( fun v -> Printf.fprintf oc "%s" v ) (List.init d ( fun i -> Printf.sprintf "(A x x%d) " (i + 1))); (* (A x x1), (A x x2), ..., (A x xd) *)
  List.iter ( fun v -> Printf.fprintf oc "%s" v ) ( List.flatten ( List.init (d - 1) (fun i -> List.init (d - i - 1) (fun j -> Printf.sprintf "(not (= x%d x%d)) " (i + 1) (i + j + 2))))); (* (not (= x1 x2)), (not (= x2 x3)), ..., (not (= xd-1 xd)) *)
  Printf.fprintf oc "))))\n";

  (* il n’ existe aucune clique de taille c *)
  Printf.fprintf oc "(assert (forall (";
  List.iter ( fun v -> Printf.fprintf oc "%s" v ) (List.init c (fun i -> Printf.sprintf "(x%d S) " (i + 1)));   (* (x1 S), (x2 S), ..., (xc S) *)
  Printf.fprintf oc ") (or ";
  List.iter ( fun v -> Printf.fprintf oc "%s" v ) (List.flatten (List.init c (fun i -> List.init (c - i - 1) (fun j -> Printf.sprintf "(not (A x%d x%d)) " (i + 1) (i + j + 2)))));  (* (not (A x1 x2)), (not (A x1 x3)), ..., (not (A x2 x3)), ..., (not (A xc-1 xc)) *)
  Printf.fprintf oc ")))\n";


  Printf.fprintf oc "(check-sat)\n";

  Printf.fprintf oc "(get-model)\n";

  close_out oc;

  print_endline "output.z3 généré";;

generate_instance ();;
