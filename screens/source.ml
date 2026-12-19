(* The log Maps writes on, as [maps]: Guitype.Log sends it to the system's
   log. *)

let src = Logs.Src.create "maps" ~doc:"Maps, the program"

module L = (val Logs.src_log src : Logs.LOG)
