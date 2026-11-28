(* définition des types et constantes *)
(* un caractère a est représenté par l'entier int_of_char a, epsilon est représenté par le caractère de code 0 *)
let nb_chars = 256
let epsilon = 0  (* pour les automates utilisant des lettres et epsilon comme états *)

type regexp = Epsilon | L of int | Union of regexp*regexp | Cat of regexp*regexp | Star of regexp

type automate_nd = {
    nb_etats: int;
    initiaux: bool array;
    terminaux: bool array;
    transitions: bool array array array  (* transitions.(q).(a) donne l'array indiquant pour chaque sommet q' si q->q' par a *)
}

type automate_d = {
    nb_etats: int;                                        
    initial: int;
    terminaux: bool array;  
    transitions: int array array  (* transitions.(q).(a) donne le sommet obtenu par lecture de a depuis q, -1 s'il n'existe pas *)
}

type langage_local = {
    prefixes: int list;
    suffixes: int list;
    facteurs: (int*int) list;
    has_epsilon: bool
}

let regexp_of_string (s:string) : regexp = (* Nikita *)
    ()  (* TODO: transforme une chaîne de caractères en la regexp qu'il représente, en écriture postfixe, tous les opérateurs sont explicites, c.f. tp thompson *)


let lineariser (e:regexp) : regexp*int*(int->int) =
    (* prend une regexp et renvoie sa version linéarisée (0 réservé pour epsilon) + le numéro du charactère max + une fonction int->int d'oubli des marques *)
    let h = Hashtbl.create nb_chars in
    let clock = ref 0 in
    let rec aux reg = 	(* regexp>regexp*)
    	match reg with
    	| Epsilon -> Epsilon
    	| L x -> begin
    		incr clock;
    		Hashtbl.add h !clock x;
    		L !clock
    		end
    	| Union (x, y) -> Union (aux x, aux y)
    	| Cat (x, y) -> Cat (aux x, aux y)
    	| Star x -> Star (aux x)
    in
    (aux e, !clock, Hashtbl.find h)


let local_of_regexp (e:regexp) : langage_local = (* Nikita *)
    ()  (* TODO: renvoie un langage_local qui représente une regexp LINEAIRE comme le langage local associé *)


let build_automate_local (lang:langage_local) (nb_local_chars:int) : automate_d =
    (* construit l'automate déterministe qui reconnait le langage local lang sur un alphabet de nb_local_chars caractères, qui est marqué *)
    let auto = {
                nb_etats=nb_local_chars+1;
                initial=0;
                terminaux=Array.make (nb_local_chars+1) false;
                transitions=Array.init (nb_local_chars+1) (fun _ -> Array.make (nb_local_chars+1) (-1))
                } in
    (* états terminaux *)
    List.iter (fun c -> auto.terminaux.(c) <- true) lang.suffixes;
    if lang.has_epsilon then auto.terminaux.(epsilon) <- true;
    (* transitions depuis epsilon *)
    List.iter (fun c -> auto.transitions.(epsilon).(c) <- c) lang.prefixes;
    (* transitions depuis les autres lettres *)
    List.iter (fun (c1, c2) -> auto.transitions.(c1).(c2) <- c2) lang.facteurs;
    auto


let unmark (automate:automate_d) (fct_oubli:int->int) : automate_nd =
    ()  (* TODO: applique l'oubli du marquage à l'automate_d local pour créer un automate_nd *)


let determiniser (automate:automate_nd) : automate_d =
    ()  (* TODO: déterminise un automate_nd en automate_d *)


let reconnait (mot:string) (automate:automate_d) : bool =
    ()  (* TODO: renvoie un bool indiquant si s est reconnu par l'automate *)



let main () =
    ()  (* TODO: logique haut niveau du programme, s'évalue au lancement *)


let () = main ()  (* évaluer la fonction main *)
