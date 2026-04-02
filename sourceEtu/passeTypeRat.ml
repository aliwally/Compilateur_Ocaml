(* Module de la passe de gestion des identifiants *)
(* doit Ãªtre conforme Ã  l'interface Passe *)
open Tds
open Exceptions
open Ast
open Type

type t1 = Ast.AstTds.programme
type t2 = Ast.AstType.programme

(*LES POINTEURS*)
let rec analyse_type_affectable af = 
  match af with 
  |AstTds.Ident n -> 
    begin
      match info_ast_to_info n with 
      | InfoFun (n,_,_) -> raise (MauvaiseUtilisationIdentifiant n) 
      | InfoConst (_,_) -> AstType.Ident(n), Int
      | InfoVar (_,t,_,_) -> AstType.Ident(n), t
    end 
  |AstTds.Deref a -> 
    begin 
      let (na, ta) = analyse_type_affectable a in 
      match ta with 
      |  Pointeur(t)-> AstType.Deref (na), t
      |  _ -> raise (TypeInattendu(ta,Undefined))
    end 

(* analyse_type_expression : AstSyntax.expression ->  *)
(* ParamÃ¨tre e : l'expression Ã  analyser *)
let rec analyse_type_expression e = 
  match e with
    |AstTds.Binaire(op, num, denom) ->
      let (astnum, typenum) = analyse_type_expression num in 
      let (astdenom, typeden) = analyse_type_expression denom in
      begin
        match op with 
        | AstSyntax.Fraction -> if (Type.est_compatible typenum typeden) then AstType.Binaire(AstType.Fraction, astnum,astdenom), Type.Rat(*typenum*) 
        else raise(TypeBinaireInattendu (AstSyntax.Fraction, typenum, typeden))
        | AstSyntax.Plus -> if ((Type.est_compatible typenum Type.Int) && (Type.est_compatible typeden Type.Int)) then AstType.Binaire(AstType.PlusInt, astnum,astdenom), Type.Int (*typenum*)
          else if ((Type.est_compatible typenum Type.Rat) && (Type.est_compatible typeden Type.Rat)) then AstType.Binaire(AstType.PlusRat, astnum,astdenom), Type.Rat(*typenum*)
          else raise (TypeBinaireInattendu (AstSyntax.Plus, typenum, typeden) )
        | AstSyntax.Mult -> if ((Type.est_compatible typenum Type.Int)&& (Type.est_compatible typeden Type.Int)) then AstType.Binaire(AstType.MultInt, astnum,astdenom), Type.Int (*typenum*)
          else if ((Type.est_compatible typenum Type.Rat) && (Type.est_compatible typeden Type.Rat)) then AstType.Binaire(AstType.MultRat, astnum,astdenom), Type.Rat(*typenum*)
          else raise (TypeBinaireInattendu (AstSyntax.Mult, typenum, typeden) )
        | AstSyntax.Equ -> if ((Type.est_compatible typenum Type.Int)&& (Type.est_compatible typeden Type.Int)) then AstType.Binaire(AstType.EquInt, astnum,astdenom), Type.Bool (*typenum*)
          else if ((Type.est_compatible typenum Type.Bool) && (Type.est_compatible typeden Type.Bool)) then AstType.Binaire(AstType.EquBool, astnum,astdenom), Type.Bool  (*typenum*)
          else raise (TypeBinaireInattendu (AstSyntax.Equ, typenum, typeden) )
        | AstSyntax.Inf -> if ((Type.est_compatible typenum Type.Int)&& (Type.est_compatible typeden Type.Int)) then AstType.Binaire(AstType.Inf, astnum,astdenom), Type.Bool  (*typenum*)
          else raise (TypeBinaireInattendu (AstSyntax.Inf, typenum, typeden) )
        end

    |AstTds.Unaire(op, num) ->
      let (astnum, typec) = analyse_type_expression num in 
      begin 
        match op with
        | AstSyntax.Numerateur -> 
          if (Type.est_compatible Type.Rat typec) then AstType.Unaire(AstType.Numerateur,astnum), Type.Int
          else
            raise (TypeInattendu(typec,Type.Rat))
        | AstSyntax.Denominateur -> 
          if (Type.est_compatible Type.Rat typec) then AstType.Unaire(AstType.Denominateur,astnum), Type.Int(*typec*) 
          else
            raise (TypeInattendu(typec, Type.Rat))
      end
(*
    | AstTds.Ident (id) -> 
      begin
        let typident = 
          match info_ast_to_info id with
           | InfoConst (_,_) -> Type.Int
           | InfoVar (_, t, _, _) -> t
           | InfoFun (n, t, _) -> raise(MauvaiseUtilisationIdentifiant n)  
        in 
        AstType.Ident(id), typident
      end 
*)
    | AstTds.Booleen (booleen) -> AstType.Booleen (booleen),Type.Bool 
    | AstTds.Entier (ent) -> AstType.Entier (ent), Type.Int 
    | AstTds.AppelFonction (a,liste_exp) -> 
        let info = info_ast_to_info(a) in
        begin
        match info with 
        | InfoFun(n,typr,typepar)->(*InfoFun of string * typ retour  * typ des param list*)
            let exp = List.map analyse_type_expression liste_exp in
            let liste_type_expr = List.map snd exp in 
            if List.length liste_type_expr <> List.length typepar then raise (TypesParametresInattendus(liste_type_expr,(List.map snd typepar))) (*lÃ  on regarde si mÃªme nombre d'arguments*)
                (*regarder si liste_type_expr et typepar mÃªme type*)
            else if not (List.for_all2 Type.est_compatible liste_type_expr (List.map snd typepar)) then raise (TypesParametresInattendus(liste_type_expr,(List.map snd typepar)))(*failwith "Pas bon type d'argument "*)
            else 
                let astexpr = List.map fst exp in 
                AstType.AppelFonction (a, astexpr), typr
            end
    (* Reference *)
    |AstTds.Ref (info_ast) ->
        begin
          match info_ast_to_info info_ast with 
          | InfoVar (n,t,_,_) -> AstType.Ref (info_ast), Pointeur(t)
          | InfoFun(n,_,_)-> raise (MauvaiseUtilisationIdentifiant n)
          | InfoConst(n,_)-> raise (MauvaiseUtilisationIdentifiant n)
        end
    (*pointeur*)
    | AstTds.Null -> AstType.Null, Pointeur(Undefined)
    | AstTds.New t -> AstType.New (t), Pointeur(t)
    |AstTds.Affectable af -> let (n,t) = analyse_type_affectable af in
      AstType.Affectable(n),t
    | AstTds.Adresse(i) ->
      begin
        let inf = info_ast_to_info i in
        match inf with 
        | InfoVar (_,ty,_,_) -> AstType.Adresse i, Pointeur (ty)
        | InfoFun(n,_,_)-> raise (MauvaiseUtilisationIdentifiant n)
        | InfoConst(n,_)-> raise (MauvaiseUtilisationIdentifiant n)
      end
     

(* analyse_type_instruction *)

(* ParamÃ¨tre oia : None si l'instruction i est dans le bloc principal,
                   Some ia oÃ¹ ia est l'information associÃ©e Ã  la fonction dans laquelle est l'instruction i sinon *)
(* ParamÃ¨tre i : l'instruction Ã  analyser *)
let rec analyse_type_instruction oia i =
  match i with
  | AstTds.Declaration (t, n, e) -> 
    let (aste, typee) = analyse_type_expression e in
      if not (Type.est_compatible t typee) then raise(TypeInattendu (typee, t))
      else 
          modifier_type_variable t n;
          AstType.Declaration(n, aste);
  
  | AstTds.Affectation (a, e) ->
    let (n_a, typa) = analyse_type_affectable a in
    let (n_e, typee) = analyse_type_expression e in
    if Type.est_compatible typa typee then
        AstType.Affectation (n_a, n_e)
    else
        raise (TypeInattendu (typee, typa))

   (*  
  | AstTds.Affectation (info, e) ->
          begin
          let i = info_ast_to_info info in
            match i with
            | InfoVar (_,t,_,_) ->
              (* VÃ©rification de la bonne utilisation des identifiants dans l'expression *)
              (* et obtention de l'expression transformÃ©e *)
              let (ne, typec) = analyse_type_expression e in
              (* Renvoie de la nouvelle affectation oÃ¹ le nom a Ã©tÃ© remplacÃ© par l'information
                 et l'expression remplacÃ©e par l'expression issue de l'analyse *)
                 if (Type.est_compatible t typec) then AstType.Affectation (info, ne)(*, typec*)
                 else raise (TypeInattendu (typec,t))
          end
          *)
  | AstTds.Empty -> 
      AstType.Empty(*, Type.Int*)
  | AstTds.Conditionnelle (c,t,e) -> 
      let (astc,typec) = analyse_type_expression c in
      if not (Type.est_compatible typec Type.Bool) then raise(TypeInattendu (typec,Type.Bool));
      let nt = analyse_type_bloc oia t in (*(nt, typet)*)
      let ne = analyse_type_bloc oia e in (*(ne, typee)*)
      AstType.Conditionnelle (astc, nt, ne)
  | AstTds.TantQue (c,b) -> 
      let (astc, typec) = analyse_type_expression c in
      if not (Type.est_compatible typec Type.Bool) then raise(TypeInattendu(typec,Type.Bool));
      let tb = analyse_type_bloc oia b in
      AstType.TantQue (astc, tb)
  | AstTds.Retour (e,info_ast) ->
      begin
      (* On rÃ©cupÃ¨re l'information associÃ©e Ã  la fonction Ã  laquelle le return est associÃ©e *)
      match oia with
        (* Il n'y a pas d'information -> l'instruction est dans le bloc principal : erreur *)
      | None -> raise RetourDansMain
        (* Il y a une information -> l'instruction est dans une fonction *)
      | Some ia ->
        (* Analyse de l'expression *)
        let (ne, typer) = analyse_type_expression e in
        begin
        match info_ast_to_info ia with 
        |InfoFun(_,t,_) ->
        if (Type.est_compatible typer t) then 
          AstType.Retour (ne,ia)
        else 
          raise (TypeInattendu(typer,t))
        end
      end
  | AstTds.Affichage (e) ->
      let (astc, typec) = analyse_type_expression(e) in 
      if (Type.est_compatible typec Type.Int) then 
        AstType.AffichageInt(astc)(*, typec*)
      else if (Type.est_compatible typec Type.Rat) then 
        AstType.AffichageRat(astc)(*, typec*)
      else if (Type.est_compatible typec Type.Bool)then 
        AstType.AffichageBool(astc)(*, typec*)
      else raise(TypeInattendu (typec, Type.Int));
  (*PROCEDURE*)
  | AstTds.RetourVoid (i) ->
      begin
      match oia with
      | None -> raise RetourDansMain
      | Some ia ->
        begin
        match info_ast_to_info ia with 
        |InfoFun(_,t,_) ->
          if (Type.est_compatible Type.Void t) then 
            AstType.RetourVoid
          else 
            raise (TypeInattendu(Type.Void,t))
        end
      end
  | AstTds.AppelProcedure (a,liste_exp) -> 
        let info = info_ast_to_info(a) in
        match info with 
        | InfoFun(n,Type.Void,typepar)->(*InfoFun of string * typ retour  * typ des param list*)
            let exp = List.map analyse_type_expression liste_exp in
            let liste_type_expr = List.map snd exp in 
            if List.length liste_type_expr <> List.length typepar then raise (TypesParametresInattendus(liste_type_expr,(List.map snd typepar))) (*lÃ  on regarde si mÃªme nombre d'arguments*)
                (*regarder si liste_type_expr et typepar mÃªme type*)
            else if not (List.for_all2 Type.est_compatible liste_type_expr (List.map snd typepar)) then raise (TypesParametresInattendus(liste_type_expr,(List.map snd typepar)))(*failwith "Pas bon type d'argument "*)
            else 
                let astexpr = List.map fst exp in 
                AstType.AppelProcedure (a, astexpr)
        | InfoFun(n, t, _) -> raise(TypeInattendu(Type.Void,t)) (*si c'est pas une procedure *)



(* analyse_type_bloc  *)
(* ParamÃ¨tre oia : None si le bloc li est dans le programme principal,
                   Some ia oÃ¹ ia est l'information associÃ©e Ã  la fonction dans laquelle est le bloc li sinon *)
(* ParamÃ¨tre li : liste d'instructions Ã  analyser *)

and analyse_type_bloc oia li = (*ok*)
  List.map (analyse_type_instruction oia) li

(* analyse_type_fonction : AstTds.fonction -> AstType.fonction *)
(* ParamÃ¨tre : la fonction Ã  analyser *)
(* VÃ©rifie la bonne utilisation des identifiants et tranforme la fonction
en une fonction de type AstType.fonction *)
let analyse_type_fonction (AstTds.Fonction(t, iafunc,lp,li))  =
  let typepar =
    List.map (fun (isRef, t, _) ->
      (isRef, if isRef then Pointeur t else t)
    ) lp
  in

  modifier_type_fonction t typepar iafunc;
  let nli =  analyse_type_bloc (Some iafunc) li in
  AstType.Fonction(iafunc, List.map (fun (isRef, _, info) -> (isRef, info)) lp, nli)
  

(* analyser : AstTds.programme ->  AstType.programme*)
(* ParamÃ¨tre : le programme Ã  analyser *)

let analyser (AstTds.Programme (fonctions,prog)) = (*ok*)
  let nf = List.map (analyse_type_fonction) fonctions in
  let nb = analyse_type_bloc None prog in
  AstType.Programme (nf,nb)


  