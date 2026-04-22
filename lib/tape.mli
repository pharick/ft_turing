type t

val make : string -> (t, string) result
val read : t -> char
val write : char -> t -> t
val move_left : blank:char -> t -> t
val move_right : blank:char -> t -> t
val to_string : min_width:int -> blank:char -> t -> string
