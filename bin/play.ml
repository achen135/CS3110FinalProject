open Quicksketch

let rec wait_for_enter () =
  match Canvas.read_screen_key () with
  | '\r' | '\n' -> true
  | '\027' | 'q' | 'Q' -> false
  | _ -> wait_for_enter ()

let top_guess ~training drawing =
  match Classifier.guess ~k:3 ~training drawing with
  | best :: _ -> [ best ]
  | [] -> []

let guess_label = function (label, _) :: _ -> label | [] -> "(none)"

let rec play training ?(guesses = []) (state : Game.state) =
  match state.phase with
  | Menu ->
      Canvas.show_screen ~title:"QuickSketch"
        [ ("Enter to start   Q to quit", false) ];
      if wait_for_enter () then play training (Game.update state Start)
  | Prompt word ->
      Canvas.show_screen
        ~title:(Printf.sprintf "Draw: %s" word)
        [
          ( Printf.sprintf "Round %d/%d | Score: %d"
              (Game.rounds_played state + 1)
              state.config.rounds state.score,
            true );
          ("Enter to draw   Q to quit", false);
        ];
      if wait_for_enter () then play training (Game.update state Ready)
  | Drawing { word; time_left } -> (
      let allow_skip = state.config.allow_skip in
      let skip_control = if allow_skip then "  S skip" else "" in
      let latest_guess = ref [] in
      let on_second drawing =
        latest_guess := top_guess ~training drawing;
        Scoring.rank_of ~target:word !latest_guess = Some 0
      in
      let prompt seconds =
        Printf.sprintf
          "Draw: %s | %.0fs left | Guess: %s\nC clear  U undo%s  Q quit" word
          seconds (guess_label !latest_guess) skip_control
      in
      let result, remaining =
        Canvas.get_live_drawing ~on_second ~prompt ~allow_skip ~time_limit:time_left
      in
      let state = Game.update state (Tick (time_left -. remaining)) in
      match result with
      | Canvas.Quit -> ()
      | Canvas.Skipped -> play training (Game.update state Skip)
      | Canvas.Timed_out drawing ->
          play training ~guesses:(top_guess ~training drawing) state
      | Canvas.Completed _ ->
          play training (Game.update state (Guesses !latest_guess)))
  | Judging _ -> play training (Game.update state (Guesses guesses))
  | Result { word; guesses; outcome; points; time_left } ->
      let emphasis =
        match outcome with
        | Game.Hit _ -> Canvas.Good
        | Game.Miss -> Canvas.Bad
        | Game.Skipped -> Canvas.Neutral
      in
      Canvas.show_screen
        ~title:(Game.outcome_to_string outcome)
        ~emphasis
        [
          (Printf.sprintf "Target: %s | Guess: %s" word (guess_label guesses), false);
          ( Printf.sprintf "+%d pts | Score %d | %.1fs left" points state.score
              time_left,
            true );
          ("Enter: next   Q: quit", false);
        ];
      if wait_for_enter () then play training (Game.update state Next)
  | Final ->
      let outcomes =
        List.map
          (fun (round : Game.round_record) -> round.outcome)
          state.history
      in
      Canvas.show_screen ~title:"Game Over"
        [
          ( Printf.sprintf "Score: %d | Accuracy: %.0f%% (%d/%d)" state.score
              (100. *. Scoring.accuracy outcomes)
              (Game.correct_count state) (Game.rounds_played state),
            true );
          ("Enter or Q to quit", false);
        ];
      print_endline (Game.summary state);
      ignore (wait_for_enter ())

let load_training words =
  let fail message =
    prerr_endline message;
    prerr_endline
      "Run python3 scripts/prepare_quickdraw.py to prepare the data.";
    exit 1
  in
  match Quickdraw_data.load "data/quickdraw_demo.tsv" with
  | Error message -> fail message
  | Ok { training; _ } -> (
      let has_training word =
        List.exists (fun (sample : Knn.sample) -> sample.label = word) training
      in
      match List.find_opt (fun word -> not (has_training word)) words with
      | Some word -> fail (Printf.sprintf "No training drawings for %s." word)
      | None -> training)

let () =
  let config = Config.default in
  let training = load_training config.words in
  let words = Game.shuffle (Random.State.make_self_init ()) config.words in
  let game = Game.init config ~words in
  Canvas.open_window ();
  Fun.protect ~finally:Canvas.close_window (fun () ->
      Graphics.set_window_title "QuickSketch - Canvas Game";
      try play training game with Graphics.Graphic_failure _ -> ())
