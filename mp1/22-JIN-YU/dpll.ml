(* MP1 2024/2025 - dpll.ml *)

open List

(* fonctions utilitaires *)
(* ----------------------------------------------------------- *)
(* filter_map : ('a -> 'b option) -> 'a list -> 'b list
   disponible depuis la version 4.08.0 de OCaml dans le module List :
   pour chaque élément de `list', appliquer `filter' :
   - si le résultat est `Some e', ajouter `e' au résultat ;
   - si le résultat est `None', ne rien y ajouter.
   Attention, cette implémentation inverse l'ordre de la liste *)
let filter_map filter list =
  let rec aux list ret =
    match list with
    | []   -> ret
    | h::t -> match (filter h) with
      | None   -> aux t ret
      | Some e -> aux t (e::ret)
  in aux list []

(* print_modele : int list option -> unit
   afficher le résultat *)
let print_modele: int list option -> unit = function
  | None   -> print_string "UNSAT\n"
  | Some modele -> print_string "SAT\n";
     let modele2 = sort (fun i j -> (abs i) - (abs j)) modele in
     List.iter (fun i -> print_int i; print_string " ") modele2;
     print_string "0\n"

(* ensembles de clauses de test *)
let exemple_3_12 = [[1;2;-3];[2;3];[-1;-2;3];[-1;-3];[1;-2]]
let exemple_7_2 = [[1;-1;-3];[-2;3];[-2]]
let exemple_7_4 = [[1;2;3];[-1;2;3];[3];[1;-2;-3];[-1;-2;-3];[-3]]
let exemple_7_8 = [[1;-2;3];[1;-3];[2;3];[1;-2]]
let systeme = [[-1;2];[1;-2];[1;-3];[1;2;3];[-1;-2]]
let coloriage = [
  [1;2;3];[4;5;6];[7;8;9];[10;11;12];[13;14;15];[16;17;18];
  [19;20;21];[-1;-2];[-1;-3];[-2;-3];[-4;-5];[-4;-6];[-5;-6];
  [-7;-8];[-7;-9];[-8;-9];[-10;-11];[-10;-12];[-11;-12];[-13;-14];
  [-13;-15];[-14;-15];[-16;-17];[-16;-18];[-17;-18];[-19;-20];
  [-19;-21];[-20;-21];[-1;-4];[-2;-5];[-3;-6];[-1;-7];[-2;-8];
  [-3;-9];[-4;-7];[-5;-8];[-6;-9];[-4;-10];[-5;-11];[-6;-12];
  [-7;-10];[-8;-11];[-9;-12];[-7;-13];[-8;-14];[-9;-15];[-7;-16];
  [-8;-17];[-9;-18];[-10;-13];[-11;-14];[-12;-15];[-13;-16];
  [-14;-17];[-15;-18]]

(* ----------------------------------------------------------- *)

(* simplifie : int -> int list list -> int list list 
   applique la simplification de l'ensemble des clauses en mettant
   le littéral l à vrai *)
let simplifie l clauses =
    filter_map (fun clause ->
        if List.mem l clause
        then None (* Clause satisfaite *)
        else if List.mem (-l) clause
        then Some (List.filter (fun x -> x != -l) clause) (* On enlève le littéral opposé *)
        else Some clause (* On garde la clause *)
    ) clauses

(* solveur_split : int list list -> int list -> int list option
   exemple d'utilisation de `simplifie' *)
(* cette fonction ne doit pas être modifiée, sauf si vous changez 
   le type de la fonction simplifie *)
let rec solveur_split clauses interpretation =
  (* l'ensemble vide de clauses est satisfiable *)
  if clauses = [] then Some interpretation else
  (* la clause vide n'est jamais satisfiable *)
  if mem [] clauses then None else
  (* branchement *) 
  let l = hd (hd clauses) in
  let branche = solveur_split (simplifie l clauses) (l::interpretation) in
  match branche with
  | None -> solveur_split (simplifie (-l) clauses) ((-l)::interpretation)
  | _    -> branche

(* tests *)
(*
let () = print_modele (solveur_split systeme [])
let () = print_modele (solveur_split coloriage [])
*)

(* solveur dpll récursif *)
(* ----------------------------------------------------------- *)

(* pur : int list list -> int
    - si `clauses' contient au moins un littéral pur, retourne
      ce littéral ;
    - sinon, lève une exception `Failure "pas de littéral pur"' *)
let pur clauses =
    (* List.fold_right concaténe toutes les clauses en une seule liste de littéraux. *)
    let list = List.fold_right (fun x acc -> if List.mem x acc then acc else x::acc) ( List.flatten clauses ) []  in
    (* List.find permet de chercher le pur dans la liste list  *)
    try List.find ( fun x -> not(List.mem (-x) list ) )  list with
        | Not_found -> failwith "pas de littéral pur"

(* unitaire : int list list -> int
    - si `clauses' contient au moins une clause unitaire, retourne
      le littéral de cette clause unitaire ;
    - sinon, lève une exception `Not_found' *)
exception Not_found
let unitaire clauses =
    let rec aux_unitaire clauses =
        match clauses with
        (* exception car pas de clause unitaire *)
        | [] -> raise Not_found
        (* si la longueur de h c 'est 1 alors c h est un unitaire sinon retourne les clauses restantes  *)
        | h :: t -> if ( List.length h ) = 1 then List.hd h else aux_unitaire t
    in aux_unitaire clauses

(* solveur_dpll_rec : int list list -> int list -> int list option *)
let rec solveur_dpll_rec clauses interpretation =
   (* l'ensemble vide de clauses est satisfiable *)
    if clauses = [] then Some interpretation
    else if mem [] clauses then None (* la clause vide n'est jamais satisfiable *)
    else try let l = unitaire clauses in
        (* existance d'un unitaire  *)
        solveur_dpll_rec (simplifie l clauses) (l :: interpretation)
    with Not_found -> (* test unitaire clauses et attrape l'exception s'il en a une *)
    (* existance d'un pur *)
    try let l = pur clauses in
      solveur_dpll_rec (simplifie l clauses) (l :: interpretation)
    with Failure _ -> (* test pur clauses et attrape l'exception s'il en a une *)
    (* branchement *)
    let l = List.hd ( List.hd clauses ) in
    let branche = solveur_dpll_rec (simplifie l clauses) (l::interpretation) in
      match branche with
      | None -> solveur_dpll_rec (simplifie (-l) clauses) ((-l) :: interpretation)
      | _ -> branche



(* tests *)
(* ----------------------------------------------------------- *)
let clauses = [[1; -2]; [-1; 2; 3]; [-3]]
let () = Printf.printf "Différence entre solveur_split et solveur_dpll_rec \n"
let () = Printf.printf "Pour 'solveur_split' : \n"
let () = print_modele(solveur_split clauses [] )
let () = Printf.printf "\nPour 'solveur_dpll_rec' : \n"
let () =print_modele (solveur_dpll_rec clauses [] )
let () = Printf.printf "\nFormule test : \n"
let () = print_modele (solveur_dpll_rec systeme [])
let () = print_modele (solveur_dpll_rec coloriage [])


let () =
  let clauses = Dimacs.parse Sys.argv.(1) in
  print_modele (solveur_dpll_rec clauses [])
