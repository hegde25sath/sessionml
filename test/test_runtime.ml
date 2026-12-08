open Sessionml
open Runtime

let test name f =
  QCheck.Test.make ~name ~count:1 QCheck.unit
    (fun () -> f ())

let send_int =
  Session_type.(Send (Int, End))

let send_two =
  Session_type.(
    Send (Int, Send (Int, End))
  )

let invalid f =
  try
    ignore (f ());
    false
  with Invalid_argument _ ->
    true

let normal_tests = [
  test "session created with dual protocols" (fun () ->
    let s = create send_int in

    protocol s A = send_int
    && protocol s B = Session_type.dual send_int
    && status s A = Open
    && status s B = Open
    && inbox s A = []
    && inbox s B = []);

  test "empty receive blocks without advancing" (fun () ->
    let s = create send_int in

    receive s B = Blocked
    && protocol s B = Session_type.dual send_int
    && status s B = Open
    && inbox s B = []);

  test "asynchronous send and FIFO receive" (fun () ->
    let s = create send_two in

    let a = send s A (VInt 10) in
    let _ = send s a (VInt 20) in

    inbox s B = [VInt 10; VInt 20]
    && protocol s A = Session_type.End
    && receive s B = Ready (VInt 10, B)
    && receive s B = Ready (VInt 20, B)
    && inbox s B = []
    && protocol s B = Session_type.End);

  test "communication in both directions" (fun () ->
    let p =
      Session_type.(
        Send (Int,
          Recv (Bool,
            Send (String, End)))
      )
    in

    let s = create p in

    let _ = send s A (VInt 42) in

    receive s B = Ready (VInt 42, B)
    && (
      let _ = send s B (VBool true) in

      receive s A = Ready (VBool true, A)
    )
    && (
      let _ = send s A (VString "hello") in

      receive s B = Ready (VString "hello", B)
    )
    && protocol s A = Session_type.End
    && protocol s B = Session_type.End);

  test "normal close handshake" (fun () ->
    let s = create Session_type.End in

    close s A = Pending
    && status s A = Closing
    && close s A = Blocked
    && close s B = Ready ()
    && status s B = Closed
    && close s A = Ready ()
    && status s A = Closed);

  test "peer drains messages while sender is closing"
    (fun () ->
      let s = create send_two in

      let _ = send s A (VInt 10) in
      let _ = send s A (VInt 20) in

      close s A = Pending
      && receive s B = Ready (VInt 10, B)
      && receive s B = Ready (VInt 20, B)
      && close s B = Ready ()
      && close s A = Ready ());

  test "incorrect payload does not change state"
    (fun () ->
      let s = create send_int in

      invalid (fun () -> send s A (VBool true))
      && protocol s A = send_int
      && inbox s B = []);

  test "premature close is rejected" (fun () ->
    let s = create send_int in

    invalid (fun () -> close s A)
    && status s A = Open);
]

let normal_properties = [
  QCheck.Test.make
    ~name:"arbitrary integer messages preserve FIFO order"
    ~count:200
    (QCheck.list QCheck.int)
    (fun values ->
      let p =
        List.fold_right
          (fun _ next ->
            Session_type.Send (Session_type.Int, next))
          values
          Session_type.End
      in

      let s = create p in

      List.iter
        (fun n -> ignore (send s A (VInt n)))
        values;

      inbox s B = List.map (fun n -> VInt n) values

      && List.for_all
        (fun n ->
          receive s B = Ready (VInt n, B))
        values

      && inbox s B = []
      && protocol s A = Session_type.End
      && protocol s B = Session_type.End);
]

let () =
  QCheck_runner.run_tests_main
    (normal_tests @ normal_properties)
