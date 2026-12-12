open CCoreSyntax
open CCorePPrint
exception TypeMismatch of ty * ty
exception LengthMismatch of int * int
exception UnboundField of id
exception UnboundType of cid
exception TypeError of string

(* exceptions *)
exception CCoreError of string
let err str = raise(CCoreError(str));;

let ty_err str = raise(TypeError(str));;
let err_expected_ty ty str = 
  raise(TypeError("["^(ty_to_string ~use_abstract_name:true ty^"] "^str)))