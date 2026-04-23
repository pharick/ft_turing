val ( let* ) : ('a, 'e) result -> ('a -> ('b, 'e) result) -> ('b, 'e) result
val with_error_context : string -> ('a, string) result -> ('a, string) result
val list_map : ('a -> ('b, 'e) result) -> 'a list -> ('b list, 'e) result
