open Type

(* Interface des arbres abstraits *)
module type Ast =
sig
   type expression
   type instruction
   type fonction
   type programme
end


(* *************************************** *)
(* AST aprÃ¨s la phase d'analyse syntaxique *)
(* *************************************** *)
module AstSyntax =
struct

(* OpÃ©rateurs unaires de Rat *)
type unaire = Numerateur | Denominateur | Reference

(* OpÃ©rateurs binaires de Rat *)
type binaire = Fraction | Plus | Mult | Equ | Inf

(*pointeurs*)
type affectable = Deref of affectable | Ident of string

(* Expressions de Rat *)
type expression =
  (* Appel de fonction reprÃ©sentÃ© par le nom de la fonction et la liste des paramÃ¨tres rÃ©els *)
  | AppelFonction of string * expression list
  (* AccÃ¨s Ã  un identifiant reprÃ©sentÃ© par son nom *)
  (*| Ident of string*)
  (* BoolÃ©en *)
  | Booleen of bool
  (* Entier *)
  | Entier of int
  (* OpÃ©ration unaire reprÃ©sentÃ©e par l'opÃ©rateur et l'opÃ©rande *)
  | Unaire of unaire * expression
  (* OpÃ©ration binaire reprÃ©sentÃ©e par l'opÃ©rateur, l'opÃ©rande gauche et l'opÃ©rande droite *)
  | Binaire of binaire * expression * expression
  (*POINTEURS*)
  
  | Null
  | Affectable of affectable
  | Adresse of string
  | New of typ
  (*REFERENCE*)
  | Ref of string
  

(* Instructions de Rat *)
type bloc = instruction list
and instruction =
  (* DÃ©claration de variable reprÃ©sentÃ©e par son type, son nom et l'expression d'initialisation *)
  | Declaration of typ * string * expression
  (* Affectation d'une variable reprÃ©sentÃ©e par son nom et la nouvelle valeur affectÃ©e *)
  | Affectation of affectable * expression
  (* DÃ©claration d'une constante reprÃ©sentÃ©e par son nom et sa valeur (entier) *)
  | Constante of string * int
  (* Affichage d'une expression *)
  | Affichage of expression
  (* Conditionnelle reprÃ©sentÃ©e par la condition, le bloc then et le bloc else *)
  | Conditionnelle of expression * bloc * bloc
  (*Boucle TantQue reprÃ©sentÃ©e par la conditin d'arrÃªt de la boucle et le bloc d'instructions *)
  | TantQue of expression * bloc
  (* return d'une fonction *)
  | Retour of expression
  (* PROCEDURE *)
  | RetourVoid
  | AppelProcedure of string * expression list
  

(* Structure des fonctions de Rat *)
(* type de retour - nom - liste des paramÃ¨tres (association type et nom) - corps de la fonction *)
type fonction = Fonction of typ * string * (bool*typ * string) list * bloc

(* Structure d'un programme Rat *)
(* liste de fonction - programme principal *)
type programme = Programme of fonction list * bloc

end


(* ********************************************* *)
(* AST aprÃ¨s la phase d'analyse des identifiants *)
(* ********************************************* *)
module AstTds =
struct

  (*pointeurs*)
  type affectable = Deref of affectable | Ident of Tds.info_ast

  (* Expressions existantes dans notre langage *)
  (* ~ expression de l'AST syntaxique oÃ¹ les noms des identifiants ont Ã©tÃ©
  remplacÃ©s par les informations associÃ©es aux identificateurs *)
  type expression =
    | AppelFonction of Tds.info_ast * expression list
    (*| Ident of Tds.info_ast*) (* le nom de l'identifiant est remplacÃ© par ses informations *)
    | Booleen of bool
    | Entier of int
    | Unaire of AstSyntax.unaire * expression
    | Binaire of AstSyntax.binaire * expression * expression
    (*POINTEURS*)
    
    | Null
    | Affectable of affectable
    | Adresse of Tds.info_ast 
    | New of typ
    
    (*REFERENCE*)
    | Ref of Tds.info_ast

  (* instructions existantes dans notre langage *)
  (* ~ instruction de l'AST syntaxique oÃ¹ les noms des identifiants ont Ã©tÃ©
  remplacÃ©s par les informations associÃ©es aux identificateurs
  + suppression de nÅ“uds (const) *)
  type bloc = instruction list
  and instruction =
    | Declaration of typ * Tds.info_ast * expression (* le nom de l'identifiant est remplacÃ© par ses informations *)
    | Affectation of affectable * expression (* le nom de l'identifiant est remplacÃ© par ses informations *)
    | Affichage of expression
    | Conditionnelle of expression * bloc * bloc
    | TantQue of expression * bloc
    | Retour of expression * Tds.info_ast  (* les informations sur la fonction Ã  laquelle est associÃ© le retour *)
    | Empty (* les nÅ“uds ayant disparus: Const *)
    (* PROCEDURE *)
    | RetourVoid of Tds.info_ast (*?*)
    | AppelProcedure of Tds.info_ast * expression list
  


  (* Structure des fonctions dans notre langage *)
  (* type de retour - informations associÃ©es Ã  l'identificateur (dont son nom) - liste des paramÃ¨tres (association type et information sur les paramÃ¨tres) - corps de la fonction *)
  type fonction = Fonction of typ * Tds.info_ast * (bool * typ * Tds.info_ast ) list * bloc

  (* Structure d'un programme dans notre langage *)
  type programme = Programme of fonction list * bloc

end


(* ******************************* *)
(* AST aprÃ¨s la phase de typage *)
(* ******************************* *)
module AstType =
struct

(* OpÃ©rateurs unaires de Rat - rÃ©solution de la surcharge *)
type unaire = Numerateur | Denominateur | Reference

(* OpÃ©rateurs binaires existants dans Rat - rÃ©solution de la surcharge *)
type binaire = Fraction | PlusInt | PlusRat | MultInt | MultRat | EquInt | EquBool | Inf

(*les pointeurs*)
type affectable = Deref of affectable | Ident of Tds.info_ast

(* Expressions existantes dans Rat *)
(* = expression de AstTds *)
type expression =
  | AppelFonction of Tds.info_ast * expression list
  (*| Ident of Tds.info_ast*)
  | Booleen of bool
  | Entier of int
  | Unaire of unaire * expression
  | Binaire of binaire * expression * expression
   (*les pointeurs*)
   
  | Null
  | Affectable of affectable
  | Adresse of Tds.info_ast 
  | New of typ
  (*REFERENCE*)
  | Ref of Tds.info_ast
  
(* instructions existantes Rat *)
(* = instruction de AstTds + informations associÃ©es aux identificateurs, mises Ã  jour *)
(* + rÃ©solution de la surcharge de l'affichage *)
type bloc = instruction list
 and instruction =
  | Declaration of Tds.info_ast * expression
  | Affectation of affectable * expression
  | AffichageInt of expression
  | AffichageRat of expression
  | AffichageBool of expression
  | Conditionnelle of expression * bloc * bloc
  | TantQue of expression * bloc
  | Retour of expression * Tds.info_ast
  | Empty (* les nÅ“uds ayant disparus: Const *)
  (* PROCEDURE *)
  | RetourVoid  (*?*)
  | AppelProcedure of Tds.info_ast * expression list
  

(* informations associÃ©es Ã  l'identificateur (dont son nom), liste des paramÃ¨tres, corps *)
type fonction = Fonction of Tds.info_ast * (bool * Tds.info_ast) list * bloc

(* Structure d'un programme dans notre langage *)
type programme = Programme of fonction list * bloc

end

(* ******************************* *)
(* AST aprÃ¨s la phase de placement *)
(* ******************************* *)
module AstPlacement =
struct

(* Expressions existantes dans notre langage *)
(* = expression de AstType  *)
type expression = AstType.expression

(* instructions existantes dans notre langage *)
type bloc = instruction list * int (* taille du bloc *)
 and instruction =
 | Declaration of Tds.info_ast * expression
 | Affectation of AstType.affectable * expression
 | AffichageInt of expression
 | AffichageRat of expression
 | AffichageBool of expression
 | Conditionnelle of expression * bloc * bloc
 | TantQue of expression * bloc
 | Retour of expression * int * int (* taille du retour et taille des paramÃ¨tres *)
 | Empty (* les nÅ“uds ayant disparus: Const *)
 (* PROCEDURE *)
  | RetourVoid (*?*)
  | AppelProcedure of Tds.info_ast * expression list
  

(* informations associÃ©es Ã  l'identificateur (dont son nom), liste de paramÃ¨tres, corps, expression de retour *)
(* Plus besoin de la liste des paramÃ¨tres mais on la garde pour les tests du placements mÃ©moire *)
type fonction = Fonction of Tds.info_ast * (bool * Tds.info_ast) list * bloc

(* Structure d'un programme dans notre langage *)
type programme = Programme of fonction list * bloc

end
