val setup : ?level:Logs.level -> ?name:string -> _ Eio.Flow.sink -> unit
val caller_tags : ?skip:string list -> unit -> Logs.Tag.set
