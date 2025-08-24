open Core

module type SYMBOL = sig
  type t [@@deriving compare, eq, sexp]
end

module MakeDFA (S : SYMBOL) = struct
  module TransitionKey = struct
    type t = int * S.t [@@deriving compare, eq, sexp]
  end

  module TransitionsMap = Map.Make (TransitionKey)

  type state = int

  type t = {
    states : state list;
    alphabet : S.t list;
    start : state;
    accept : state list;
    transitions : state TransitionsMap.t;
  }
  [@@warning "-69"]

  let create states alphabet start accept transitions =
    let transitions =
      List.map transitions ~f:(fun (start, symbol, next) ->
          ((start, symbol), next))
      |> TransitionsMap.of_alist_exn
    in
    { states; alphabet; start; accept; transitions }

  let accept dfa input =
    let rec step state input =
      match input with
      | [] -> List.mem dfa.accept state ~equal:Int.equal
      | symbol :: symbols -> (
          match Map.find dfa.transitions (state, symbol) with
          | Some next -> step next symbols
          | None -> false)
    in
    step dfa.start input
end

module CharSym = struct
  type t = char [@@deriving compare, eq, sexp]
end

module CharDFA = MakeDFA (CharSym)

let () =
  let dfa =
    CharDFA.create [ 0; 1; 2 ] [ '0'; '1' ] 0 [ 2 ]
      [
        (0, '0', 1);
        (0, '1', 0);
        (1, '0', 1);
        (1, '1', 2);
        (2, '0', 1);
        (2, '1', 0);
      ]
  in
  printf "%b\n" (CharDFA.accept dfa (String.to_list "01"))
