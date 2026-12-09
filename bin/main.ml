open Sessionml

let examples = [
  "normal", Examples.normal;
  "abandon", Examples.abandon;
  "explicit-cancel", Examples.explicit_cancel;
  "discard", Examples.discard;
  "wrong-payload", Examples.wrong_payload;
  "reuse", Examples.reuse;
  "drain", Examples.drain;
]

let main () =
  let example_name = ref "normal" in
  let mode_name = ref "linear" in
  let trace = ref false in
  let show_core = ref false in
  let max_rounds = ref 100_000 in

  let options = [
    "--example",
      Arg.Symbol (
        List.map fst examples,
        (fun s -> example_name := s)
      ),
      " Select an example program";

    "--mode",
      Arg.Symbol (
        ["linear"; "affine"],
        (fun s -> mode_name := s)
      ),
      " Select the typing discipline";

    "--trace",
      Arg.Set trace,
      " Print communication events";

    "--show-core",
      Arg.Set show_core,
      " Print the elaborated program";

    "--max-rounds",
      Arg.Set_int max_rounds,
      " Set the execution round limit";
  ] in

  Arg.parse options
    (fun s ->
      raise (Arg.Bad ("unexpected argument: " ^ s)))
    "SessionML: affine session-typed communication";

  if !max_rounds < 0 then (
    prerr_endline "Round limit must be nonnegative";
    exit 2
  );

  let mode =
    if !mode_name = "affine" then
      Typing.Affine
    else
      Typing.Linear
  in

  let program =
    List.assoc !example_name examples
  in

  Printf.printf
    "Example: %s\nMode: %s\n"
    !example_name !mode_name;

  match Typing.elaborate mode program with
  | Error err ->
      Printf.printf "Rejected: %s\n"
        (Pretty.type_error err);

      1

  | Ok core ->
      print_endline "Accepted";

      if !show_core then (
        print_endline "\nElaborated core:";

        print_endline
          (Pretty.program (Core.to_syntax core));

        print_newline ()
      );

      let report =
        Eval.run ~max_rounds:!max_rounds core
      in

      if !trace then (
        print_endline "\nCommunication trace:";

        List.iter
          (fun (side, event) ->
            Printf.printf "  %s: %s\n"
              (Pretty.side side)
              (Pretty.event event))
          report.events
      );

      Printf.printf "\nResult: %s\n"
        (Pretty.termination report.termination);

      Printf.printf "Process A: %s\n"
        (Pretty.process_result report.a);

      Printf.printf "Process B: %s\n"
        (Pretty.process_result report.b);

      Printf.printf "Scheduler rounds: %d\n"
        report.rounds;

      match report.termination with
      | Eval.Completed -> 0
      | Eval.Stuck -> 2
      | Eval.RoundLimit -> 2

let () = exit (main ())
