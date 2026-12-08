(* définition des types et constantes *)
(* un caractère a est représenté par l'entier int_of_char a, epsilon est représenté par le caractère de code 0 *)
let nb_chars = 256
(* pour les automates utilisant des lettres et epsilon comme états : *)
let epsilon = 0
let sigma = nb_chars

type regexp = 
    | Epsilon
    | L of int
    | Union of regexp*regexp
    | Cat of regexp*regexp
    | Star of regexp

exception Invalid_regexp of string
exception Break

type automate_nd = {
    nb_etats: int;
    initial : int; (*ce n'est pas le cas général mais on en n'a pas besoin*)
    terminaux: bool array;
    transitions: bool array array array  (* transitions.(q).(a) donne l'array indiquant pour chaque sommet q' si q->q' par a *)
}

type automate_d = {
    nb_etats: int;  (* pour l'automate local, c'est égal à nb_chars_local+1 *)
    initial: int;
    terminaux: bool array;
    transitions: int array array (* transitions.(q).(a) donne le sommet obtenu par lecture de a depuis q, -1 s'il n'existe pas *)
}

type langage_local = {
    prefixes: int list;
    suffixes: int list;
    facteurs: (int * int) list;
    has_epsilon: bool
}

let rec pow2 (n:int) : int =
    (* calcule 2 puissance n *)
    if n=0 then 1
    else 2*(pow2 (n-1))


(* Inspiré de https://en.wikipedia.org/wiki/Reverse_Polish_notation
Quelques examples:
    Notation infixe <=> Notation postfixe |> Utilisation de regexp_of_string
    "a@b" <=> "ab@" |> regexp_of_string "ab@"
    "(a|c)@(b|d)" <=> "db|ca|@" |> regexp_of_string "db|ca|@"
    "((a@b)|(c@d))*" <=> "dc@ba@|*" |> regexp_of_string "dc@ba@|*"
 *)
let regexp_of_string (s : string) : regexp =
    print_string ("TRANSFORMATION DE LA STRING EN OBJET REGEXP\n");
    (* transforme une chaîne de caractères en la regexp qu'il représente, en écriture postfixe, tous les opérateurs sont explicites, c.f. tp thompson *)
    let stack = Stack.create () in
    let pop1 op =
        (* pops une expression régulière pour un opérateur unaire *)
        match Stack.pop_opt stack with
        | Some e -> e
        | None -> raise (Invalid_regexp ("Pas assez d'opérandes pour l'opérateur " ^ op))
    in
    let pop2 op =
        (* extrait deux valeurs d'expressions régulières pour les opérateurs binaires *)
        match Stack.pop_opt stack, Stack.pop_opt stack with
        | Some left, Some right -> (left, right)
        | _ -> raise (Invalid_regexp ("Pas assez d'opérandes pour l'opérateur " ^ op))
    in
    String.iter (fun c ->
        match c with
        | '?' -> let rexp = pop1 "?" in Stack.push (Union (rexp, Epsilon)) stack
        | '*' -> let rexp = pop1 "*" in Stack.push (Star rexp) stack
        | '|' -> let (l, r) = pop2 (String.make 1 c) in Stack.push (Union (l, r)) stack
        | '@' -> let (l, r) = pop2 (String.make 1 c) in Stack.push (Cat (l, r)) stack
        | '.' -> Stack.push (L sigma) stack
        | _ -> let code = Char.code c in
               if code >= 2 && code < nb_chars then Stack.push (L code) stack
               else raise (Invalid_regexp ("Charactère hors range"))
    ) s;
    match Stack.pop_opt stack with
    (* dépile l'unique élément restant = une expression régulière finale *)
    | Some res ->
            if Stack.is_empty stack then res
            else raise (Invalid_regexp "Opérandes superflus restent sur la pile")
    | None -> raise (Invalid_regexp "Expression régulière est vide")


let lineariser (e:regexp) : regexp * int * (int->int) =
    print_string ("LINEARISATION DE LA REGEXP\n");
    (* prend une regexp et renvoie sa version linéarisée (0 réservé pour epsilon) + le nombre de chars locaux + une fonction int->int d'oubli des marques *)
    let h = Hashtbl.create nb_chars in
    let clock = ref 0 in  (* commencera à 1 *)
    let rec aux (reg:regexp) : regexp =  (* construit la regexp linéaire *)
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
    in let res = aux e in
    (res, !clock, Hashtbl.find h)


let rec produit_cartesien (l1 : 'a list) (l2 : 'b list) : ('a * 'b) list =
    (* Génère toutes les paires possibles (x, y) des éléments de l1 et l2 *)
    match l1 with
    | [] -> []
    | x :: xs -> (List.map (fun y -> (x, y)) l2) @ (produit_cartesien xs l2)


let rec local_of_regexp (e : regexp) : langage_local =
    print_string ("TRANSFORMATION DE LA REGEXP EN LANGAGE LOCAL (RECURSIF)\n");
    (* Renvoie un langage_local qui représente une regexp LINEAIRE comme le langage local associé *)
    match e with
    | Epsilon ->
            {
                prefixes = [];
                suffixes = [];
                facteurs = [];
                has_epsilon = true
            }
    | L c ->
            {
                prefixes = [c];
                suffixes = [c];
                facteurs = [];
                has_epsilon = false
            }
    | Union (e1, e2) ->
            let l1 = local_of_regexp e1 in
            let l2 = local_of_regexp e2 in
            {
                prefixes = l1.prefixes @ l2.prefixes;
                suffixes = l1.suffixes @ l2.suffixes;
                facteurs = l1.facteurs @ l2.facteurs;
                has_epsilon = l1.has_epsilon || l2.has_epsilon
            }
    | Cat (e1, e2) ->
            let l1 = local_of_regexp e1 in
            let l2 = local_of_regexp e2 in
            {
                prefixes = if l1.has_epsilon then l1.prefixes @ l2.prefixes
                           else l1.prefixes;
                suffixes = if l2.has_epsilon then l2.suffixes @ l1.suffixes
                           else l2.suffixes;
                (* Formule: F(e1@e2) = F(e1) U F(e2) U (S(e1) X P(e2)) *) 
                facteurs = l1.facteurs @ l2.facteurs @ (produit_cartesien l1.suffixes l2.prefixes);
                has_epsilon = l1.has_epsilon && l2.has_epsilon
            }
    | Star e ->
            let l = local_of_regexp e in
            {
                prefixes = l.prefixes;
                suffixes = l.suffixes;
                (* Formule: F(e_étoile) = F(e) U (S(e) X P(e)) *)
                facteurs = l.facteurs @ (produit_cartesien l.suffixes l.prefixes);
                has_epsilon = true
            }


let build_automate_local (lang:langage_local) (nb_local_chars:int) : automate_d =
    print_string ("CONSTRUCTION DE L'AUTOMATE LOCAL\n");
    (* construit l'automate déterministe qui reconnait le langage local lang sur un alphabet de nb_local_chars caractères, qui est marqué *)
    let n = nb_local_chars+1 in
    let auto = {
                nb_etats=n;
                initial=0;
                terminaux=Array.make n false;
                transitions=Array.init n (fun _ -> Array.make n (-1))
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
    print_string ("RETIRER LE MARQUAGE DE L'AUTOMATE LOCAL\n");
    (* applique l'oubli du marquage à l'automate_d local pour créer un automate_nd *)
    let n = automate.nb_etats in
    let i = automate.initial in
    let t = Array.init n (fun j -> automate.terminaux.(j)) in
    let trans = Array.init n
        (fun _ -> Array.init nb_chars
            (fun _ -> Array.make n false))
    in
    for q = 0 to n-1 do
        for a = 0 to n-2 do  (* l'automate est local, il possède nb_chars_local+1 états *)
            if automate.transitions.(q).(a) <> -1 then
            trans.(q).(fct_oubli a).(automate.transitions.(q).(a)) <- true
        done
    done;
    {
     nb_etats = n;
     initial = i;
     terminaux = t;
     transitions = trans
    }


let determiniser (automate:automate_nd) : automate_d =
    print_string ("DETERMINISER L'AUTOMATE\n");
    (* déterminise un automate_nd en automate_d (attention : temps et espace exponentiel) *)
    (* amélioration possible : préalablement calculer les parties accessibles (pas de changement pire cas mais souvent mieux) *)
    let n = pow2 automate.nb_etats in
    let nchars = n-1 in
    let index_of_part (part:bool array) : int =
        (* associer à une partie son indice correspondant *)
        (* à l'indice, on ajoute 1 pour le 1er élément, 2 pour le 2e, 4 pour le 3e, etc. *)
        let index = ref 0 in
        Array.iteri (fun i b -> index := !index + (if b then pow2 i else 0)) part;
        !index
    in
    let part_of_index (i:int) : bool array =
        (* inversement, donne la partie associée à l'index *)
        let arr = Array.make automate.nb_etats false in
        let index = ref i in
        let counter = ref automate.nb_etats in
        while !counter >= 0 do
            if !index mod 2 = 1 then arr.(automate.nb_etats-(!counter)) <- true;
            index := !index/2;
            decr counter
        done;
        arr
    in
    let delta_partie (partie:bool array) (a:int) : bool array =
        (* prend une partie des états de l'automate initial et renvoie la partie des états alors accessibles en lisant a *)
        let new_part = Array.make automate.nb_etats false in
        for q=0 to automate.nb_etats-1 do
            if partie.(q) then  (* pour chaque état de la partie donnée en entrée *)
                for q'=0 to automate.nb_etats-1 do
                    if automate.transitions.(q).(a).(q') || automate.transitions.(q).(sigma).(q')  (* si q->q' en lisant a (on peut emprunter sigma) *)
                    then new_part.(q') <- true
                done
        done;
        new_part
    in
    let ad = {
              nb_etats=n;
              initial=pow2 automate.initial;
              terminaux=Array.make n false;
              transitions=Array.init n (fun _ -> Array.make nchars (-1))
             } in
    (* déterminer parties terminales *)
    for sp=0 to n-1 do  (* itération sur chaque partie (par index) *)
        let partie = part_of_index sp in
        try
        for t=0 to automate.nb_etats-1 do  (* vérifier si un élément de la partie est terminal *)
            if partie.(t) && automate.terminaux.(t) then begin
                ad.terminaux.(sp) <- true;
                raise Break
            end
        done
        with Break -> ()
    done;
    (* calculer les transitions *)
    for sp=0 to n-1 do  (* itération sur chaque partie (par index) *)
        for c=0 to nchars-1 do  (* itération sur les caractères (ASCII) possibles *)
            ad.transitions.(sp).(c) <- index_of_part (delta_partie (part_of_index sp) c)
        done
    done;
    ad


let reconnait (mot:string) (automate:automate_d) : bool =
    print_string ("RECONNAITRE LE MOT "^mot^" AVEC L'AUTOMATE DETERMINISTE\n");
    (* renvoie un bool indiquant si le mot est reconnu *)
    let delta q a =
        automate.transitions.(q).(a)
    in
    let n = String.length mot in
    let rec move q index =
        if index = n then q
        else move (delta q (int_of_char mot.[index])) (index+1)
    in
    automate.terminaux.(move automate.initial 0)




let process_line (line:string) (automate:automate_d) =
    (* traitement d'une ligne seule = un mot, on l'affiche si elle est reconnue par l'automate = la regexp *)
    if reconnait line automate then print_string line

let process (input:in_channel) (reg:string) =
    (* traitement unique de toute l'entrée *)
    (* on construit l'automate déterminisé une bonne fois pour toutes *)
    let true_regexp = regexp_of_string reg in
    let lin_regexp, nb_local_chars, unmarker = lineariser true_regexp in
    let local_lang = local_of_regexp lin_regexp in
    let auto_loc = build_automate_local local_lang nb_local_chars in
    let automate_non_deter = unmark auto_loc unmarker in
    let automate_final = determiniser automate_non_deter in
    (* on traite chaque ligne une par une *)
    try
        while true do
            let line = Stdlib.input_line input in
            process_line line automate_final
        done
    with End_of_file -> ()

let process_once_test (word:string) (reg:string) =
    (* traitement unique de toute l'entrée, pour tests *)
    (* on construit l'automate déterminisé une bonne fois pour toutes *)
    let true_regexp = regexp_of_string reg in
    let lin_regexp, nb_local_chars, unmarker = lineariser true_regexp in
    let local_lang = local_of_regexp lin_regexp in
    let auto_loc = build_automate_local local_lang nb_local_chars in
    let automate_non_deter = unmark auto_loc unmarker in
    let automate_final = determiniser automate_non_deter in
    (* on traite chaque ligne une par une *)
    process_line word automate_final

let main () =
    (* Vérifie que l'expression régulière est bien présente en premier
     argument. Sinon, on affiche un message indiquant comment utiliser
     ce programme et on quitte avec un code d'erreur de `1`. *)
    let argc = Array.length Sys.argv in
    if argc < 2 || argc > 3 then begin
        Printf.printf "usage : %s regex [file]\n%!" Sys.argv.(0);
        exit 1
    end;
    (* S'il y a un deuxième argument c'est qu'il faut lire dans ce fichier, sinon, on utilise l'entrée standard. *)
    let input =
        if (argc = 3) then Stdlib.open_in Sys.argv.(2)
        else Stdlib.stdin
    in
    let reg = Sys.argv.(1) in
    Printf.printf
        "* Regexp you entered is '%s'\n* Reading from %s\n\n%!"
        reg
        (if argc = 3 then Sys.argv.(2) else "stdin");
    process input reg;
    if argc = 3 then Stdlib.close_in input


(* let () = main ()  (* évaluer la fonction main *) *)
