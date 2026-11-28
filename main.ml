(* définition des types, éventuellement changer pour adapter à l'usage *)
(* un caractère a est représenté par l'entier int_of_char a *)
let nb_chars = 256

type regexp = Epsilon | L of int | Union of regexp*regexp | Cat of regep*regexp | Star of regexp

type automate_nd = {
    nb_etats: int;
    initiaux: bool array;
    terminaux: bool array;
    transitions: bool array array array  (* transitions.(q).(a) donne l'array indiquant pour chaque sommet q' si q->q' par a *)
}

type automate_d = {
    nb_etats: int;                                        
    initiaux: bool array;
    terminaux: bool array;  
    transitions: int array array  (* transitions.(q).(a) donne le sommet obtenu par lecture de a, -1 s'il n'existe pas *)
}

type langage_local = {
    prefixes: int list;
    suffixes: int list;
    facteurs: int*int list;
    has_epsilon: bool
}

let regexp_of_string (s:string) : regexp = (* Nikita *)
    ()  (* TODO: transforme une chaîne de caractères en la regexp qu'il représente, en écriture postfixe, tous les opérateurs sont explicites, c.f. tp thompson *)


let lineariser (e:regexp) : regexp*(int->int) = (*Basile*)
    let h = Hashtbl.create nb_chars in
    let rec aux reg clock = 	(* regexp->int->regexp*)
    	match reg with
    	| Epsilon -> Epsilon
    	| L x -> begin
    			Hashtbl.add h clock x;
    			L clock
    		end
    	| Union (x, y) -> Union (aux x (clock + 1), aux y (clock + 1))
    	| Cat (x, y) -> Cat (aux x (clock + 1), aux y (clock + 1))
    	| Star x -> Star aux x (clock + 1) (*les nouveaux indices créés par cette fonction pour la regexp ne sont pas consécutifs mais cela n'a pas d'importance*)
    in
    (aux e 0, Hashtbl.find h)


let local_of_regexp (e:regexp) : langage_local = (* Nikita *)
    ()  (* TODO: renvoie un langage_local qui représente une regexp LINEAIRE comme le langage local associé *)


let build_automate_local (lang:langage_local) : automate_d =
    ()  (* TODO: construit l'automate_d qui reconnait le langage local lang *)


let unmark (automate:automate_d) (fct_oubli:int->int) : automate_nd =
    ()  (* TODO: applique l'oubli du marquage à l'automate_d local pour créer un automate_nd *)


let determiniser (automate:automate_nd) : automate_d =
    ()  (* TODO: déterminise un automate_nd en automate_d *)


let reconnait (mot:string) (automate:automate_d) : bool =
    ()  (* TODO: renvoie un bool indiquant si s est reconnu par l'automate *)



let main () =
    ()  (* TODO: logique haut niveau du programme, s'évalue au lancement *)


let () = main ()  (* évaluer la fonction main *)
