(* Module de la passe de gestion des identifiants *)
(* doit Ãªtre conforme Ã  l'interface Passe *)
open Tds
open Exceptions
open Ast

type t1 = Ast.AstSyntax.programme
type t2 = Ast.AstTds.programme

(* LES POINTEURS*)

let rec analyse_tds_affectable tds modif a = 
  match a with 
  |AstSyntax.Deref ai ->
    AstTds.Deref(analyse_tds_affectable tds modif ai)
  |AstSyntax.Ident n ->
    begin
      match chercherGlobalement tds n with
      | None -> raise (IdentifiantNonDeclare n)  
      | Some i -> 
        begin
          match (info_ast_to_info i) with 
          | InfoFun(_,_,_) -> raise(MauvaiseUtilisationIdentifiant n)
          | InfoVar(_,_,_,_) -> AstTds.Ident(i)
          | InfoConst(_,_) ->
            if modif then raise (MauvaiseUtilisationIdentifiant n) (*?*)
            else 
              AstTds.Ident(i)
        end 
    end 




(* analyse_tds_expression : tds -> AstSyntax.expression -> AstTds.expression *)
(* ParamÃ¨tre tds : la table des symboles courante *)
(* ParamÃ¨tre e : l'expression Ã  analyser *)
(* VÃ©rifie la bonne utilisation des identifiants et tranforme l'expression
en une expression de type AstTds.expression *)
(* Erreur si mauvaise utilisation des identifiants *)
let rec analyse_tds_expression tds e = (*(AstTds.Booleen true) (* failwith "todo"*)*)
  match e with
    |AstSyntax.Binaire(op, num, denom) ->
      let astnum = analyse_tds_expression tds num in 
      let astdenom = analyse_tds_expression tds denom in
      AstTds.Binaire(op, astnum,astdenom);

    |AstSyntax.Unaire(op, num) ->
      let astnum =analyse_tds_expression tds num in 
      AstTds.Unaire(op,astnum);
(*
    | AstSyntax.Ident (id) -> 
      begin 
      match chercherGlobalement tds id with
      | None -> raise(IdentifiantNonDeclare id );
      
      | Some a->
        let info = info_ast_to_info(a) in
        begin
        match info with 
        | InfoVar(_,_,_,_) -> AstTds.Ident (a);
        | InfoFun(n,_,_)->
        raise(MauvaiseUtilisationIdentifiant n);
        | InfoConst(_,_) -> AstTds.Ident(a);
        end
          
      end 
*)
    | AstSyntax.Booleen (booleen) -> AstTds.Booleen (booleen)
    | AstSyntax.Entier (ent) -> AstTds.Entier (ent)
    | AstSyntax.AppelFonction (n, l) ->
      begin 
      match chercherGlobalement tds n with
      | None -> raise(IdentifiantNonDeclare n );
      
      | Some a->
        let info = info_ast_to_info(a) in
        let astl = List.map (analyse_tds_expression tds) l in 
        begin
        match info with 
        | InfoVar(_,_,_,_) ->raise(MauvaiseUtilisationIdentifiant n); 
        | InfoFun(_,_,_)->AstTds.AppelFonction(a, astl);
        
        | InfoConst(_,_) ->raise(MauvaiseUtilisationIdentifiant n); 
        end
      end 
  (* LES POINTEURS*)
    | AstSyntax.Null -> AstTds.Null
    | AstSyntax.New t -> AstTds.New t
    | AstSyntax.Affectable a ->
      AstTds.Affectable(analyse_tds_affectable tds false a)
    |  AstSyntax.Adresse n ->
      begin
        match chercherGlobalement tds n with
        | None -> raise (IdentifiantNonDeclare n)  
        | Some i -> 
          begin
            match (info_ast_to_info i) with
            | InfoVar (_,_,_,_) -> AstTds.Adresse(i)
            |  _ -> raise (MauvaiseUtilisationIdentifiant n)
          end 
      end 
  
  (*REFERENCE*)
  | AstSyntax.Ref (id) -> 
      begin 
      match chercherGlobalement tds id with
      | None -> raise(IdentifiantNonDeclare id )
      
      | Some a->
        let info = info_ast_to_info(a) in
        begin
        match info with 
              | InfoVar(_,_,_,_) -> AstTds.Ref a
              | InfoConst(_,_) -> AstTds.Ref a
              | InfoFun(n,_,_) -> raise(MauvaiseUtilisationIdentifiant n)
        end
          
      end 
   


(* analyse_tds_instruction : tds -> info_ast option -> AstSyntax.instruction -> AstTds.instruction *)
(* ParamÃ¨tre tds : la table des symboles courante *)
(* ParamÃ¨tre oia : None si l'instruction i est dans le bloc principal,
                   Some ia oÃ¹ ia est l'information associÃ©e Ã  la fonction dans laquelle est l'instruction i sinon *)
(* ParamÃ¨tre i : l'instruction Ã  analyser *)
(* VÃ©rifie la bonne utilisation des identifiants et tranforme l'instruction
en une instruction de type AstTds.instruction *)
(* Erreur si mauvaise utilisation des identifiants *)
let rec analyse_tds_instruction tds oia i =
  match i with
  | AstSyntax.Declaration (t, n, e) ->
      begin
        match chercherLocalement tds n with
        | None ->
            (* L'identifiant n'est pas trouvÃ© dans la tds locale,
            il n'a donc pas Ã©tÃ© dÃ©clarÃ© dans le bloc courant *)
            (* VÃ©rification de la bonne utilisation des identifiants dans l'expression *)
            (* et obtention de l'expression transformÃ©e *)
            let ne = analyse_tds_expression tds e in
            (* CrÃ©ation de l'information associÃ©e Ã  l'identfiant *)
            let info = InfoVar (n,Undefined, 0, "") in
            (* CrÃ©ation du pointeur sur l'information *)
            let ia = info_to_info_ast info in
            (* Ajout de l'information (pointeur) dans la tds *)
            ajouter tds n ia;
            (* Renvoie de la nouvelle dÃ©claration oÃ¹ le nom a Ã©tÃ© remplacÃ© par l'information
            et l'expression remplacÃ©e par l'expression issue de l'analyse *)
            AstTds.Declaration (t, ia, ne)
        | Some _ ->
            (* L'identifiant est trouvÃ© dans la tds locale,
            il a donc dÃ©jÃ  Ã©tÃ© dÃ©clarÃ© dans le bloc courant *)
            raise (DoubleDeclaration n)
      end
  | AstSyntax.Affectation (a,e) ->
    begin
    match a with 
   | Deref a1 -> 
        let ne = analyse_tds_expression tds e in
        let na = analyse_tds_affectable tds false a in
        AstTds.Affectation(na, ne)
   | Ident(n) ->
      begin
        match chercherGlobalement tds n with
        | None ->
          (* L'identifiant n'est pas trouvÃ© dans la tds globale. *)
          raise (IdentifiantNonDeclare n)
        | Some info ->
          (* L'identifiant est trouvÃ© dans la tds globale,
          il a donc dÃ©jÃ  Ã©tÃ© dÃ©clarÃ©. L'information associÃ©e est rÃ©cupÃ©rÃ©e. *)
          begin
            match info_ast_to_info info with
            | InfoVar _ ->
              (* VÃ©rification de la bonne utilisation des identifiants dans l'expression *)
              (* et obtention de l'expression transformÃ©e *)
              let ne = analyse_tds_expression tds e in
              (* Renvoie de la nouvelle affectation oÃ¹ le nom a Ã©tÃ© remplacÃ© par l'information
                 et l'expression remplacÃ©e par l'expression issue de l'analyse *)
              let na = analyse_tds_affectable tds false a in
              AstTds.Affectation (na, ne)
            |  _ ->
              (* Modification d'une constante ou d'une fonction *)
              raise (MauvaiseUtilisationIdentifiant n)
          end
      end
    end
  | AstSyntax.Constante (n,v) ->
      begin
        match chercherLocalement tds n with
        | None ->
          (* L'identifiant n'est pas trouvÃ© dans la tds locale,
             il n'a donc pas Ã©tÃ© dÃ©clarÃ© dans le bloc courant *)
          (* Ajout dans la tds de la constante *)
          ajouter tds n (info_to_info_ast (InfoConst (n,v)));
          (* Suppression du noeud de dÃ©claration des constantes devenu inutile *)
          AstTds.Empty
        | Some _ ->
          (* L'identifiant est trouvÃ© dans la tds locale,
          il a donc dÃ©jÃ  Ã©tÃ© dÃ©clarÃ© dans le bloc courant *)
          raise (DoubleDeclaration n)
      end
  | AstSyntax.Affichage e ->
      (* VÃ©rification de la bonne utilisation des identifiants dans l'expression *)
      (* et obtention de l'expression transformÃ©e *)
      let ne = analyse_tds_expression tds e in
      (* Renvoie du nouvel affichage oÃ¹ l'expression remplacÃ©e par l'expression issue de l'analyse *)
      AstTds.Affichage (ne)
  | AstSyntax.Conditionnelle (c,t,e) ->
      (* Analyse de la condition *)
      let nc = analyse_tds_expression tds c in
      (* Analyse du bloc then *)
      let tast = analyse_tds_bloc tds oia t in
      (* Analyse du bloc else *)
      let east = analyse_tds_bloc tds oia e in
      (* Renvoie la nouvelle structure de la conditionnelle *)
      AstTds.Conditionnelle (nc, tast, east)
  | AstSyntax.TantQue (c,b) ->
      (* Analyse de la condition *)
      let nc = analyse_tds_expression tds c in
      (* Analyse du bloc *)
      let bast = analyse_tds_bloc tds oia b in
      (* Renvoie la nouvelle structure de la boucle *)
      AstTds.TantQue (nc, bast)
  | AstSyntax.Retour (e) ->
      begin
      (* On rÃ©cupÃ¨re l'information associÃ©e Ã  la fonction Ã  laquelle le return est associÃ©e *)
      match oia with
        (* Il n'y a pas d'information -> l'instruction est dans le bloc principal : erreur *)
      | None -> raise RetourDansMain
        (* Il y a une information -> l'instruction est dans une fonction *)
      | Some ia ->
        (* Analyse de l'expression *)
        let ne = analyse_tds_expression tds e in
        AstTds.Retour (ne,ia)
      end
  (*PROCEDURE*)
  | AstSyntax.RetourVoid ->
      begin
      match oia with
      | None -> raise RetourDansMain
      | Some ia ->
        AstTds.RetourVoid (ia)
      end
  | AstSyntax.AppelProcedure (n, l) ->
      begin 
      match chercherGlobalement tds n with
      | None -> raise(IdentifiantNonDeclare n );
      | Some a->
        let info = info_ast_to_info(a) in
        let astl = List.map (analyse_tds_expression tds) l in 
        begin
        match info with 
        | InfoVar(_,_,_,_) ->raise(MauvaiseUtilisationIdentifiant n); 
        | InfoFun(_,_,_)->AstTds.AppelProcedure(a, astl);
        
        | InfoConst(_,_) ->raise(MauvaiseUtilisationIdentifiant n); 
        end
      end 


(* analyse_tds_bloc : tds -> info_ast option -> AstSyntax.bloc -> AstTds.bloc *)
(* ParamÃ¨tre tds : la table des symboles courante *)
(* ParamÃ¨tre oia : None si le bloc li est dans le programme principal,
                   Some ia oÃ¹ ia est l'information associÃ©e Ã  la fonction dans laquelle est le bloc li sinon *)
(* ParamÃ¨tre li : liste d'instructions Ã  analyser *)
(* VÃ©rifie la bonne utilisation des identifiants et tranforme le bloc en un bloc de type AstTds.bloc *)
(* Erreur si mauvaise utilisation des identifiants *)
and analyse_tds_bloc tds oia li =
  (* EntrÃ©e dans un nouveau bloc, donc crÃ©ation d'une nouvelle tds locale
  pointant sur la table du bloc parent *)
  let tdsbloc = creerTDSFille tds in
  (* Analyse des instructions du bloc avec la tds du nouveau bloc.
     Cette tds est modifiÃ©e par effet de bord *)
   let nli = List.map (analyse_tds_instruction tdsbloc oia) li in
   (* afficher_locale tdsbloc ; *) (* dÃ©commenter pour afficher la table locale *)
   nli

let analyse_tds_param tds (bool, t,n) =
  match chercherLocalement tds n with
        | None ->
            (* CrÃ©ation de l'information associÃ©e Ã  l'identfiant *)
            let info = InfoVar (n,t, 0, "") in
            (* CrÃ©ation du pointeur sur l'information *)
            let ia = info_to_info_ast info in
            (* Ajout de l'information (pointeur) dans la tds *)
            ajouter tds n ia;
            (bool, t, ia)
        | Some _ ->
            (* L'identifiant est trouvÃ© dans la tds locale,
            il a donc dÃ©jÃ  Ã©tÃ© dÃ©clarÃ© dans le bloc courant *)
            raise (DoubleDeclaration n)

(* analyse_tds_fonction : tds -> AstSyntax.fonction -> AstTds.fonction *)
(* ParamÃ¨tre tds : la table des symboles courante *)
(* ParamÃ¨tre : la fonction Ã  analyser *)
(* VÃ©rifie la bonne utilisation des identifiants et tranforme la fonction
en une fonction de type AstTds.fonction *)
(* Erreur si mauvaise utilisation des identifiants *)
let analyse_tds_fonction maintds (AstSyntax.Fonction(t,n,lp,li))  =
  (*let tdsfunc = creerTDSFille maintds in
  let nb = analyse_tds_bloc tdsfunc  li in
  AstTds.Fonction(t, , , li)*)
  match chercherGlobalement maintds n with
    | None ->
        let tdsfunc = creerTDSFille maintds in (*les param de la fonction, pour pas qu'ils ecrasent ceux du main*)
        let donneefunc = InfoFun (n, t, List.map (fun (isRef, typ, _) -> (isRef, typ)) lp) in
        let iafunc = info_to_info_ast donneefunc in
        ajouter maintds n iafunc;(*on ajoute les infos dans la tds main*)
        let np = List.map (analyse_tds_param tdsfunc) lp in(*les param*)
        let nb = analyse_tds_bloc tdsfunc (Some iafunc) li in (*le bloc*)
        AstTds.Fonction(t, iafunc, np, nb)
    | Some _ -> 
        raise (DoubleDeclaration n)


(* analyser : AstSyntax.programme -> AstTds.programme *)
(* ParamÃ¨tre : le programme Ã  analyser *)
(* VÃ©rifie la bonne utilisation des identifiants et tranforme le programme
en un programme de type AstTds.programme *)
(* Erreur si mauvaise utilisation des identifiants *)
let analyser (AstSyntax.Programme (fonctions,prog)) =
  let tds = creerTDSMere () in
  let nf = List.map (analyse_tds_fonction tds) fonctions in
  let nb = analyse_tds_bloc tds None prog in
  AstTds.Programme (nf,nb)
