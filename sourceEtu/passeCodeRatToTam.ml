(* Module de la passe de gestion des identifiants *)
(* doit Ãªtre conforme Ã  l'interface Passe *)
(*
open Tds
open Exceptions
open Ast
open Type
open Code

type t1 = Ast.AstPlacement.programme
type t2 = string


let rec analyse_code_expression e = 
  match e with 
  | AstType.AppelFonction(i,l) ->
    begin
      let info = info_ast_to_info i in
      match info with 
      | InfoFun(n,_,lp) ->
          let rec generer_code_args liste_params liste_args =
            match liste_params with
            | [] -> ""  (* Zero args *)
            | (isRef, typ)::params ->
                let arg = List.hd liste_args in
                let reste_args = List.tl liste_args in
                let code = 
                  if isRef then
                    match arg with
                    | AstType.Ident(id) -> 
                        (match info_ast_to_info id with
                         | InfoVar(_, _, dep, base) -> Tam.loada dep base
                         | _ -> failwith "ref doit être variable")
                    | _ -> failwith "ref doit être variable"
                  else
                    analyse_code_expression arg
                in
                code ^ generer_code_args params reste_args
          in
          generer_code_args params l ^ Tam.call "LB" n
          end 
  | AstType.Ident(id) -> failwith "apres"
  | AstType.Booleen(boolean) ->
      if boolean then Tam.loadl_int 1
      else Tam.loadl_int 0
  | AstType.Entier(ent) -> Tam.loadl_int ent
  | AstType.Unaire(op, num) ->
    (analyse_code_expression num) ^ 
    begin
      match op with 
      | Numerateur -> Tam.pop 0 1
      | Denominateur -> Tam.pop 1 1
    end 
  | AstType.Binaire (op, num, denom) ->
    (analyse_code_expression num) ^ (analyse_code_expression denom) ^ 
    begin
      match op with 
      | Fraction -> "" 
      | PlusInt -> Tam.subr "IAdd"
      | PlusRat -> Tam.call "LB" "RAdd"
      | MultInt ->Tam.subr "IMul"
      | MultRat -> Tam.call "LB" "RMul"
      | EquInt -> Tam.subr "IEq"
      | EquBool ->Tam.subr "IEq"  
      | Inf -> Tam.subr "ILss"
    end
  (*Reference*)
  | AstType.Ref(info_ast) ->
      begin
        match info_ast_to_info info_ast with 
        | InfoVar (n,t,_,_) -> 
            Tam.load_address (Type.getTaille t) n
        | InfoFun(n,_,_)-> raise (MauvaiseUtilisationIdentifiant n)
        | InfoConst(n,_)-> raise (MauvaiseUtilisationIdentifiant n)
      end 



(* analyse_tds_instruction : tds -> info_ast option -> AstSyntax.instruction -> AstTds.instruction *)
(* ParamÃ¨tre ia : la table des symboles courante *)
(* ParamÃ¨tre i :  *)
(* *)
(* Erreur si *)
let rec analyse_code_instruction ia i =
match i with
| AstPlacement.Declaration(ia, e) -> 
  begin
    let info = info_ast_to_info ia in 
    match info with 
    | InfoVar(_,t,d,r) -> 
      let ti = Type.getTaille t in
      analyse_code_expression(e)^Tam.store ti d r
  end 
| AstPlacement.Affectation(ia, e) -> failwith "faire pointeurs"

| AstPlacement.AffichageInt(e) -> analyse_code_expression(e) ^ Tam.subr "IOut"
| AstPlacement.AffichageRat(e) -> analyse_code_expression(e) ^ Tam.call "LB" "ROut"
| AstPlacement.AffichageBool(e) -> analyse_code_expression(e) ^ Tam.subr "IOut"
| AstPlacement.Conditionnelle(c,t,e) -> 
  let etiquette_1 = Code.getEtiquette()in
  let etiquette_2 = Code.getEtiquette()in
  analyse_code_expression c ^ Tam.jumpif 0 etiquette_1 ^ (List.fold_left (fun acc i -> acc ^ analyse_code_instruction ia i) "" (fst t)) ^ Tam.jump etiquette_2 ^ 
  Tam.label etiquette_1 ^ (List.fold_left (fun acc i -> acc ^ analyse_code_instruction ia i) "" (fst e)) ^ Tam.label etiquette_2 
| AstPlacement.TantQue(c,b) ->
  let etiquette_1 = Code.getEtiquette()in
  let etiquette_2 = Code.getEtiquette()in
  Tam.label etiquette_1 ^ analyse_code_expression c ^ Tam.jumpif 0 etiquette_2 ^
  (List.fold_left (fun acc i -> acc ^ analyse_code_instruction ia i) "" (fst b)) ^ Tam.jump etiquette_1 ^ Tam.label etiquette_2

| AstPlacement.Retour(e,tr,tp) -> analyse_code_expression(e)^ Tam.return tr tp 
| Empty -> ""
(*PROCEDURE*)
| AstPlacement.RetourVoid -> Tam.return 0 0
| AstPlacement.AppelProcedure(i,l) ->
  begin
    let info = info_ast_to_info i in
    match info with 
    | InfoFun(n,Type.Void,_) -> List.fold_left(fun acc e -> acc ^ analyse_code_expression e)""l ^ Tam.call "LB" n
    | InfoFun(n, t, _) -> raise(TypeInattendu(Type.Void,t)) (*si c'est pas une procedure *)
  end

  



and analyse_code_bloc li = 
  List.fold_left (fun acc i -> acc ^ analyse_code_instruction None i) "" li



let analyse_code_fonction (AstPlacement.Fonction(ia,_,li)) = 
  let info = info_ast_to_info ia in
    match info with 
    | InfoFun(n,_,_) -> 
      Tam.label n ^ analyse_code_bloc (fst li) (*?*)

let analyser (AstPlacement.Programme (fonctions,progr)) =
  Code.getEntete() ^ (* les fonctions *)
  "main" ^ analyse_code_bloc (fst progr) (*?*) ^ Tam.halt
  Code.getEntete() ^(*les fonctions*) ^
  "main" ^ analyse_code_bloc progr (*?*) ^ halt

*)
