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
  for i = 1 to s do
    Printf.fprintf oc "s%d " i
  done;
  Printf.fprintf oc ")))\n";

  (* le predicat A(si ,sj) est vrai si l’ arete entre les sommets si et sj existe, faux sinon *)
  Printf.fprintf oc "(declare-fun A (S S) Bool)\n";

  (* pas d’aretes qui bouclent *)
  Printf.fprintf oc "(assert (forall ((x S) (y S)) (=> (A x y) (not (= x y)))))\n";

  (* le graphe n’est pas dirige *)
  Printf.fprintf oc "(assert (forall ((x S) (y S)) (=> (A x y) (A y x))))\n";

  (* le degre de chaque sommet est au moins d *)
  Printf.fprintf oc "(assert (forall ((x S)) (exists (";
  for i = 1 to d do
    Printf.fprintf oc "(x%d S) " i (* (x1 S), (x2 S), ..., (xd S) *)
  done;

  Printf.fprintf oc ") (and ";
  for i = 1 to d do
    Printf.fprintf oc "(A x x%d) " i (* (A x x1), (A x x2), ..., (A x xd) *)
  done;

  Printf.fprintf oc "(not (= x%d x%d)) " d 1; (* (not (= xd x1)) *)
  for i = 1 to d - 1 do
    Printf.fprintf oc "(not (= x%d x%d)) " i (i + 1) (* (not (= x1 x2)), (not (= x2 x3)), ..., (not (= xd-1 xd)) *)
  done;

  Printf.fprintf oc "))))\n";

  (* il n’ existe aucune clique de taille c *)
  Printf.fprintf oc "(assert (forall (";
  for i = 1 to c do
    Printf.fprintf oc "(x%d S) " i (* (x1 S), (x2 S), ..., (xc S) *)
  done;

  Printf.fprintf oc ") (or ";
  for i = 1 to c do
    for j = i + 1 to c do
      Printf.fprintf oc "(not (A x%d x%d)) " i j (* (not (A x1 x2)), (not (A x1 x3)), ..., (not (A x2 x3)), ..., (not (A xc-1 xc)) *)
    done
  done;

  Printf.fprintf oc ")))\n";

  Printf.fprintf oc "(check-sat)\n";

  Printf.fprintf oc "(get-model)\n";

  close_out oc;

  print_endline "output.z3 généré";;

generate_instance ();;
