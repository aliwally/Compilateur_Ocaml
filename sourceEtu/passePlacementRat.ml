(* Module de la passe de gestion des identifiants *)
(* doit être conforme à l'interface Passe *)
open Tds

open Ast
open Type


type t1 = Ast.AstType.programme
type t2 = Ast.AstPlacement.programme

let rec getTailleParam ty taille =
  match ty with 
  |[] -> taille
  |h::q -> let th = getTaille h in
            getTailleParam q (taille+th)


(*dep: int et reg: string*)
let rec analyse_placement_instruction reg dep i =
match i with
| AstType.Declaration (ia,e) -> 
  let info_i = info_ast_to_info ia in
  begin
    match info_i with
    | InfoVar  (_,t,_,_) -> modifier_adresse_variable dep reg ia;
    let dep2 = 
      if (Type.est_compatible t Type.Rat) then
        dep + 2
      else
        dep + 1
    in
      AstPlacement.Declaration(ia,e), dep2
   | _ -> failwith "ce n'est pas une déclaration" 
  end
| AstType.Conditionnelle (n,t,e) -> 
  let bloc1 = analyse_placement_bloc reg dep t in
  let bloc2 = analyse_placement_bloc reg dep e in
  AstPlacement.Conditionnelle (n,bloc1,bloc2), dep
| AstType.TantQue (n,b) ->
  let bloc = analyse_placement_bloc reg dep b in
  AstPlacement.TantQue(n,bloc), dep
| AstType.Affectation (info, e) -> AstPlacement.Affectation(info,e), dep
| AstType.AffichageInt (e) -> AstPlacement.AffichageInt(e),dep
| AstType.AffichageRat (e) -> AstPlacement.AffichageRat(e),dep
| AstType.AffichageBool (e) -> AstPlacement.AffichageBool(e),dep
| AstType.Retour (e, i) -> 
  begin
  match info_ast_to_info i with 
  | InfoFun (_,tyret, par) ->
    let taillepar = getTailleParam (List.map snd par) 0 in
    let tailleret = getTaille tyret in 
    AstPlacement.Retour(e,tailleret,taillepar),dep
  | _ -> failwith "ce n'est pas une fonction" 

  end 
| AstType.Empty -> AstPlacement.Empty, dep
(*PROCEDURE*)
| AstType.RetourVoid -> AstPlacement.Empty, dep
| AstType.AppelProcedure(e,l) -> AstPlacement.AppelProcedure(e,l), dep




and analyse_placement_bloc reg dep li =
match li with
| [] ->  ([],0)
| i::q ->
let (ni, ndep) = analyse_placement_instruction reg dep i in
let (liste,dep2) = analyse_placement_bloc reg ndep q in
(ni::liste,dep2 ) (*+ ndep - dep*)


let rec analyse_placement_param dep lp = 
(*match lp with
| [] ->  ([],0)
| i::q ->
let (ni, ndep) = analyse_placement_instruction "LB" dep i in
let (liste,dep2) = analyse_placement_bloc "LB" ndep q in
(ni::liste,dep2 + ndep - dep)*)
  (*match lp with
  | [] -> [] 
  | (isRef, i)::q -> 
    begin 
    match info_ast_to_info i with 
    |InfoVar(_,typevar,_,_) ->
        let taille = getTaille typevar in 
        modifier_adresse_variable (dep-taille) "LB" i;
        (isRef, i)::analyse_placement_param (dep-taille) q
    end *)
    match List.rev lp with
    | [] -> []
    | (isRef, i)::q ->
      begin
      let taille = if isRef then 1 else
        match info_ast_to_info i with
        | InfoVar(_, typevar, _, _) -> getTaille typevar
        | _ -> failwith "taille erreur"
      in
      modifier_adresse_variable (dep - taille) "LB" i;
      (isRef, i) :: analyse_placement_param (dep - taille) q
      end
    | _ -> failwith "echec parametres"


let analyse_placement_fonction (AstType.Fonction(ia,lp,li)) =  
  let param = analyse_placement_param 0 lp in
  let bloc = analyse_placement_bloc "LB" 3 li in 
  AstPlacement.Fonction(ia,param,bloc)
  

let analyser (AstType.Programme (fonctions,prog)) =
  let nf = List.map analyse_placement_fonction fonctions in
  let nb = analyse_placement_bloc "SB" 0 prog in
  AstPlacement.Programme (nf,nb)
