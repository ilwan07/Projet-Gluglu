(* définition des types et constantes *)
(* un caractère a est représenté par l'entier int_of_char a, epsilon est représenté par le caractère de code 0 *)
let nb_chars = 128
(* pour les automates utilisant des lettres et epsilon comme états : *)
let epsilon = 0
let sigma = int_of_char '.'

type regexp = 
    | Epsilon
    | L of int
    | Union of regexp*regexp
    | Cat of regexp*regexp
    | Star of regexp

exception Invalid_regexp
exception Break
exception Retour of regexp

let etoile = int_of_char '*'
let union = int_of_char '|'
let ptinter = int_of_char '?'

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
    transitions: int array array; (* transitions.(q).(a) donne le sommet obtenu par lecture de a depuis q, -1 s'il n'existe pas *)
    coaccessibles: bool array  (* permet de savoir si un état est coaccessible, ou un array vide si non utilisé *)
}

type langage_local = {
    prefixes: int list;
    suffixes: int list;
    facteurs: (int * int) list;
    has_epsilon: bool
}


let rev_stack stk =
    (*renvoie une pile qui est le renversé de stk*)
    let kts = Stack.create () in
    while not (Stack.is_empty stk) do
        Stack.push (Stack.pop stk) kts
    done;
    kts

let rec cat_bourrin (stk : regexp Stack.t) : regexp =
    (*Concatène bêtement les regexps de la stack*)
    match Stack.pop_opt stk with
    | None -> raise Invalid_regexp
    | Some x -> if (Stack.length stk) = 0
                then x
                else Cat (x, cat_bourrin stk)

let rec onion (stk : regexp Stack.t) : regexp =
    (* applique l'union à des blocs regexp où l'etoile et le point d'interrogation ont déjà été gérés*)
    let wstk = Stack.create () in
    try
    while not (Stack.is_empty stk) do
        match Stack.pop stk with
        | L x -> if x = union then raise (Retour (Union (cat_bourrin (rev_stack wstk), onion stk)))
                else Stack.push (L x) wstk
        | x -> Stack.push x wstk
    done;
    cat_bourrin (rev_stack wstk)
    with Retour x -> x
 

let et_eps (stk : regexp Stack.t) : regexp =
    (*prend une regexp sans parenthèses et applique les étoiles et points d'interrogation*)
    let wstk = Stack.create () in
    while not (Stack.is_empty stk) do
        match Stack.pop stk with
        | L x -> if x = etoile then begin
                                    match Stack.pop_opt wstk with
                                    | None -> raise Invalid_regexp
                                    | Some y -> Stack.push (Star y) wstk
                                    end
                else if x = ptinter then begin
                                    match Stack.pop_opt wstk with
                                    | None -> raise Invalid_regexp
                                    | Some y -> Stack.push (Union (y, Epsilon)) wstk
                                    end
                else Stack.push (L x) wstk
        | x -> Stack.push x wstk
    done;
    onion (rev_stack wstk)



let regexp_of_string regs =
    (* transforme une string en regexp prise en notation infixe *)
    let rec deparentheseuse index =
    (*considère la string regs à partir de index et renvoie la regexp associée à l'expression jusqu'à la parenthese fermante associée*)
        let stk = Stack.create () in
        let i = ref index in
        while (!i < String.length regs) && (regs.[!i]<>')') do
            if regs.[!i] = '('
                then begin let (reg, ni) = deparentheseuse (!i+1) in
                    Stack.push reg stk;
                    i := ni
                    end
            else begin
            Stack.push (L (int_of_char regs.[!i])) stk;
            incr i
            end
        done;
        (et_eps (rev_stack stk), !i+1)
    in
    let (youpi, _) = deparentheseuse 0 in
    youpi



let lineariser (e:regexp) : regexp * int * (int->int) =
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
    (* construit l'automate déterministe qui reconnait le langage local lang sur un alphabet de nb_local_chars caractères, qui est marqué *)
    let n = nb_local_chars+1 in
    let auto = {
                nb_etats=n;
                initial=0;
                terminaux=Array.make n false;
                transitions=Array.init n (fun _ -> Array.make n (-1));
                coaccessibles=[||]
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
    (* applique l'oubli du marquage à l'automate_d local pour créer un automate_nd *)
    let n = automate.nb_etats in
    let i = automate.initial in
    let t = Array.copy automate.terminaux in
    let trans = Array.init n
        (fun _ -> Array.init nb_chars
            (fun _ -> Array.make n false))
    in
    for q = 0 to n-1 do
        for a = 1 to n-1 do  (* l'automate est local, il possède nb_chars_local+1 états *)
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


let graphe_miroir (g:int array array) : bool array array array =
    (* renvoie les transitions du graphe_nd miroir *)
    let n = Array.length g in
    let nb_labels = Array.length g.(0) in
    let miroir = Array.init n
        (fun _ -> Array.init nb_labels
            (fun _ -> Array.make n false))
    in
    for u=0 to n-1 do
        for a=0 to nb_labels-1 do
            let u' = g.(u).(a) in
            if u' >= 0 then miroir.(u').(a).(u) <- true
        done
    done;
    miroir


let update_coaccessibles (auto:automate_d) : unit =
    (* prend un automate avec les co-accessibles initialisés à false, et remplit l'array pour savoir si les sommets sont co-accessibles *)
    let n = auto.nb_etats in
    let miroir = graphe_miroir auto.transitions in
    (* on effectue un dfs dans le graphe miroir, en notant les sommets rencontrés comme co-accessibles dans le graphe d'origine *)
    let rec visiter (u:int) : unit =
        if not auto.coaccessibles.(u) then begin  (* on utilise auto.coaccessibles comme l'array des sommets vus *)
            auto.coaccessibles.(u) <- true;
            for a=0 to nb_chars-1 do
                Array.iteri (fun v has_edge -> if has_edge then visiter v) miroir.(u).(a)
            done
        end
    in
    for s=0 to n-1 do
        (* on effectue le dfs depuis chaque état terminal *)
        if auto.terminaux.(s) then visiter s
    done

let determiniser (automate:automate_nd) : automate_d =
    (* déterminise un automate_nd en automate_d *)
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
    let parties_utiles () : int * (bool array->int) * (int->bool array) =
        (* détecte les parties accessibles de l'automate des parties pour éviter de toutes les utiliser *)
        (* renvoie le nombre de parties à utiliser, et une fonction de passage de la partie à l'indexe, et inversement, avec des index à partirde 0 et qui se suivent *)
        let to_process = Stack.create () in  (* parties à traiter *)
        let () = Stack.push (Array.init automate.nb_etats (fun i->i=automate.initial)) to_process in  (* partie de l'élément initial *)
        let counter = ref 0 in
        let get_index = Hashtbl.create automate.nb_etats in
        let get_part = Hashtbl.create automate.nb_etats in
        while not (Stack.is_empty to_process) do
            let partie = Stack.pop to_process in
            match Hashtbl.find_opt get_index partie with
            | Some _ -> ()  (* on ne traite pas une partie déjà considérée auparavant *)
            | None -> begin
                      Hashtbl.add get_index partie !counter;
                      Hashtbl.add get_part !counter partie;
                      incr counter;
                      for c=0 to nb_chars-1 do  (* lire chaque caractère depuis la partie *)
                          Stack.push (delta_partie partie c) to_process
                      done
                      end
        done;
        !counter, Hashtbl.find get_index, Hashtbl.find get_part
    in
    let n, index_of_part, part_of_index = parties_utiles () in
    let ad = {
              nb_etats=n;
              initial=index_of_part (Array.init automate.nb_etats (fun i->i=automate.initial));
              terminaux=Array.make n false;
              transitions=Array.init n (fun _ -> Array.make nb_chars (-1));
              coaccessibles=Array.make n false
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
        for c=0 to nb_chars-1 do  (* itération sur les caractères (ASCII) possibles *)
            ad.transitions.(sp).(c) <- index_of_part (delta_partie (part_of_index sp) c)
        done
    done;
    update_coaccessibles ad;
    ad


let reconnait (automate:automate_d) (mot:string) (depart:int) : int option =
    (* renvoie un Some x indiquant si le mot, qui commence à depart inclus, est reconnu jusqu'à x inclus, qui est maximal, None sinon *)
    let delta q a =
        automate.transitions.(q).(a)
    in
    let maxmatch = ref None in
    let n = String.length mot in
    let rec move q index =
        if automate.terminaux.(q) then maxmatch := Some (index-1);
        if index = n || not automate.coaccessibles.(q) then ()  (* on s'arrête à la fin ou si on est sûr de ne jamais matcher *)
        else move (delta q (int_of_char mot.[index])) (index+1)
    in
    move automate.initial depart;
    !maxmatch


let process_line (line:string) (automate:automate_d) =
    (* traitement d'une ligne seule = un mot, on l'affiche si elle est reconnue par l'automate = la regexp *)
    (* on match le plus tôt possible, puis on continue avec la suite *)
    let had_match = ref false in
    let display_str = ref "" in
    let rec verif i = (* affiche si la ligne satisfait la regexp en partant de i et jusqu'à un certain point, pour toute position i pertinente *)
        if i<String.length line then
        match reconnait automate line i with
        | None -> begin display_str := !display_str ^ (String.make 1 line.[i]); verif (i+1) end
        | Some j -> begin
                    let matched = String.init (j-i+1) (fun p->line.[i+p]) in
                    display_str := !display_str ^ ("\027[31m"^matched^"\027[0m");
                    had_match := true;
                    if j<i then begin  (* avancer quand même si le mot vide est matché *)
                        display_str := !display_str ^ (String.make 1 line.[i]);
                        verif (i+1)
                    end
                    else verif (j+1)
                    end
    in verif 0;
    if !had_match then print_string (!display_str^"\n")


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

let main () =
    (* Vérifie que l'expression régulière est bien présente en premier
     argument. Sinon, on affiche un message indiquant comment utiliser
     ce programme et on quitte avec un code d'erreur de `1`. *)
    let argc = Array.length Sys.argv in
    if argc < 2 || argc > 3 then begin
        Printf.printf "usage : %s regex [file]\n%!" Sys.argv.(0);
    end else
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


let () = main ()  (* évaluer la fonction main *)
