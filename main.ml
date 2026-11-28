(* définition des types, éventuellement changer pour adapter à l'usage *)
(* un caractère a est représenté par l'entier int_of_char a *)
(* test coucou *)

type regexp = Empty | Epsilon | L of int | Union of int*int | Cat of int*int | Star of int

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


let regexp_of_string s =
    ()  (* TODO: transforme une chaîne de caractères en la regexp qu'il représente, en écriture postfixe, tous les opérateurs sont explicites, c.f. tp thompson *)


let lineariser e =
    ()  (* TODO: prend une regexp et renvoie sa version linéarisée + une fonction int->int d'oubli des marques *)


let local_of_regexp e =
    ()  (* TODO: renvoie un langage_local qui représente une regexp LINEAIRE comme le langage local associé *)


let build_automate_local lang =
    ()  (* TODO: construit l'automate_d qui reconnait le langage local lang *)


let unmark automate fct_oubli =
    ()  (* TODO: applique l'oubli du marquage à l'automate_d local pour créer un automate_nd *)


let determiniser automate =
    ()  (* TODO: déterminise un automate_nd en automate_d *)


let reconnait s automate =
    ()  (* TODO: renvoie un bool indiquant si s est reconnu par l'automate *)



let main () =
    ()  (* TODO: logique haut niveau du programme, s'évalue au lancement *)
