type side =
  | A
  | B

type payload =
  | VInt of int
  | VBool of bool
  | VString of string
  | VUnit

type lifecycle =
  | Open
  | Closing
  | Closed
  | Abandoned

type 'a outcome =
  | Ready of 'a
  | Blocked
  | Pending
  | Cancelled

type t

val create : Session_type.t -> t

val peer : side -> side

val status : t -> side -> lifecycle

val protocol : t -> side -> Session_type.t

val inbox : t -> side -> payload list

val send : t -> side -> payload -> side

val receive : t -> side -> (payload * side) outcome

val close : t -> side -> unit outcome

val cancel : t -> side -> unit
