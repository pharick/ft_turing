type t

val make : blank:char -> string -> t
val read : t -> char
val write : char -> t -> t
val move_left : t -> t
val move_right : t -> t
val to_string : width:int -> t -> string
