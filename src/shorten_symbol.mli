(** Shorten demangled C++ symbol names for display.

    Collapses template parameters to [<...>] and strips trailing function
    parameter lists. Handles operator overloads correctly. *)

val shorten : string -> string
