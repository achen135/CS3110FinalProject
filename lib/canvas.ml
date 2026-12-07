open Graphics

let scale = 2
let text_height = 50
let pen_width = 4 * scale
let time_bar_height = 4

(* Size of the drawing area on screen, in window pixels. *)
let area_w = Drawing.width * scale
let area_h = Drawing.height * scale
let canvas_bg = rgb 250 250 248
let ink = rgb 45 45 45
let strip_bg = rgb 232 232 228
let border_color = rgb 190 190 182
let cursor_color = rgb 70 130 200
let good_color = rgb 40 150 70
let bad_color = rgb 190 60 60
let subtitle_color = rgb 95 92 85
let displayed_text = ref ""
let bar_fraction = ref None (* Some f while a timed round is draining. *)

let open_window () =
  open_graph (Printf.sprintf " %dx%d" area_w (area_h + text_height));
  set_window_title "QuickSketch";
  auto_synchronize false;
  displayed_text := "";
  bar_fraction := None

let close_window () = try close_graph () with Graphic_failure _ -> ()

(* Drawing points are in canvas coordinates; multiply by [scale] to get window
   pixels. *)
let draw_stroke stroke =
  match List.map (fun (x, y) -> (x * scale, y * scale)) stroke with
  | [] -> ()
  | [ (x, y) ] -> fill_circle x y (pen_width / 2)
  | (x, y) :: rest as points ->
      moveto x y;
      List.iter (fun (x, y) -> lineto x y) rest;
      (* Segments alone leave visible notches at sharp turns at this pen
         width; a dot at every point rounds the joints. *)
      List.iter (fun (x, y) -> fill_circle x y (pen_width / 2)) points

let draw_cursor (x, y) =
  set_color cursor_color;
  draw_circle (x * scale) (y * scale) ((pen_width / 2) + 3)

let time_bar_color fraction =
  if fraction > 0.5 then rgb 95 165 95
  else if fraction > 0.15 then rgb 215 165 60
  else rgb 195 75 70

let draw_time_bar ~y fraction =
  let fraction = max 0. (min 1. fraction) in
  set_color (time_bar_color fraction);
  fill_rect 0 y (int_of_float (float_of_int area_w *. fraction)) time_bar_height

(* Repaints the text strip from [displayed_text] and, if a timed round is
   active, the draining time bar above it. Centralized so every repaint
   (whether triggered by [render] or by a text/timer update) shows the same
   state instead of each caller tracking it separately. *)
let draw_strip () =
  let bar_h =
    match !bar_fraction with Some _ -> time_bar_height | None -> 0
  in
  let content_top = area_h + text_height - bar_h in
  set_color strip_bg;
  fill_rect 0 (area_h + 1) area_w (text_height - 1);
  (match !bar_fraction with
  | None -> ()
  | Some f -> draw_time_bar ~y:content_top f);
  set_color black;
  let lines = String.split_on_char '\n' !displayed_text in
  let _, line_h = text_size "Ag" in
  List.iteri
    (fun i line ->
      moveto 8 (content_top - ((i + 1) * (line_h + 4)));
      draw_string line)
    lines

let render ?cursor d =
  set_color canvas_bg;
  fill_rect 0 0 area_w area_h;
  set_color ink;
  set_line_width pen_width;
  List.iter draw_stroke (Drawing.strokes d);
  set_line_width 1;
  set_color border_color;
  draw_rect 0 0 (area_w - 1) (area_h - 1);
  moveto 0 area_h;
  lineto area_w area_h;
  (match cursor with Some p -> draw_cursor p | None -> ());
  (* The pen can extend above the drawing area at its top edge. Repaint the
     prompt strip before presenting the completed frame. *)
  draw_strip ();
  synchronize ()

let show_text s =
  displayed_text := s;
  bar_fraction := None;
  draw_strip ();
  synchronize ()

let show_timed_text s ~fraction =
  displayed_text := s;
  bar_fraction := Some fraction;
  draw_strip ();
  synchronize ()

type emphasis = Neutral | Good | Bad

let emphasis_color = function
  | Neutral -> ink
  | Good -> good_color
  | Bad -> bad_color

let show_screen ~title ?(emphasis = Neutral) subtitle =
  let window_h = area_h + text_height in
  set_color canvas_bg;
  fill_rect 0 0 area_w window_h;
  let lines = (title, true) :: subtitle in
  let _, line_h = text_size "Ag" in
  let line_gap = line_h + 10 in
  let block_h = List.length lines * line_gap in
  let max_w =
    List.fold_left (fun acc (line, _) -> max acc (fst (text_size line))) 0 lines
  in
  let pad_x = 28 and pad_y = 20 in
  let box_w = max_w + (2 * pad_x) in
  let box_h = block_h + (2 * pad_y) in
  let box_x = (area_w - box_w) / 2 in
  let box_y = (window_h - box_h) / 2 in
  set_color strip_bg;
  fill_rect box_x box_y box_w box_h;
  set_color border_color;
  draw_rect box_x box_y (box_w - 1) (box_h - 1);
  let top = box_y + box_h - pad_y - line_h in
  List.iteri
    (fun i (line, bold) ->
      let w, _ = text_size line in
      let x = (area_w - w) / 2 in
      let y = top - (i * line_gap) in
      set_color (if i = 0 then emphasis_color emphasis else subtitle_color);
      moveto x y;
      draw_string line;
      if bold then (
        moveto (x + 1) y;
        draw_string line))
    lines;
  synchronize ()

type drawing_result =
  | Submitted of Drawing.t
  | Timed_out of Drawing.t
  | Skipped
  | Quit

type drawing_event = Input of status | Deadline | Accepted

let rec loop ~next ~allow_skip ~allow_submit d down cursor =
  let continue = loop ~next ~allow_skip ~allow_submit in
  match next d with
  | Deadline -> Timed_out (Drawing.end_stroke d)
  | Accepted -> Submitted (Drawing.end_stroke d)
  | Input st when st.keypressed -> (
      match st.key with
      | 'c' | 'C' ->
          render ?cursor Drawing.empty;
          continue (Drawing.clear d) st.button cursor
      | 'u' | 'U' ->
          let d' = Drawing.undo_last_stroke d in
          render ?cursor d';
          continue d' st.button cursor
      | ('\r' | '\n') when allow_submit ->
          if Drawing.is_empty d then continue d down cursor
          else Submitted (Drawing.end_stroke d)
      | ('s' | 'S') when allow_skip -> Skipped
      | '\027' | 'q' | 'Q' -> Quit
      | _ -> continue d down cursor)
  | Input st ->
      let p = (st.mouse_x / scale, st.mouse_y / scale) in
      let in_window =
        0 <= st.mouse_x && st.mouse_x < area_w && 0 <= st.mouse_y
        && st.mouse_y < area_h + text_height
      in
      let cursor' = if in_window then Some p else None in
      let d' =
        match (st.button, down) with
        | true, false when in_window -> Drawing.start_stroke p d
        | true, true -> Drawing.add_point p d
        | false, true -> Drawing.end_stroke d
        | _ -> d
      in
      if d' != d || cursor' <> cursor then render ?cursor:cursor' d';
      continue d' st.button cursor'

let get_drawing ~prompt =
  show_text prompt;
  render Drawing.empty;
  let next _ =
    Input
      (wait_next_event [ Button_down; Button_up; Mouse_motion; Key_pressed ])
  in
  try
    match
      loop ~next ~allow_skip:false ~allow_submit:true Drawing.empty false None
    with
    | Submitted drawing -> Some drawing
    | Timed_out _ | Skipped | Quit -> None
  with Graphic_failure _ -> None

let run_timed_drawing ~on_second ~prompt ~allow_skip ~time_limit =
  if not (Float.is_finite time_limit && time_limit > 0.) then
    invalid_arg
      "Canvas.get_timed_drawing: time_limit must be finite and positive";
  try
    let shown = ref (ceil time_limit) in
    show_timed_text (prompt !shown) ~fraction:1.0;
    render Drawing.empty;
    let deadline = Unix.gettimeofday () +. time_limit in
    let remaining () =
      max 0. (min time_limit (deadline -. Unix.gettimeofday ()))
    in
    let time_left = ref time_limit in
    let last_second = ref 0. in
    let next drawing =
      (* Wait at most one sampling interval so inactivity cannot pause the clock. *)
      Unix.sleepf (min 0.008 (remaining ()));
      time_left := remaining ();
      if !time_left = 0. then Deadline
      else (
        let seconds = ceil !time_left in
        let elapsed = floor (time_limit -. !time_left) in
        let guess_due = Option.is_some on_second && elapsed > !last_second in
        if guess_due then last_second := elapsed;
        let accepted =
          match on_second with
          | Some check when guess_due -> check drawing
          | _ -> false
        in
        if accepted then Accepted
        else (
          if guess_due || seconds <> !shown then (
            shown := seconds;
            show_timed_text (prompt seconds) ~fraction:(seconds /. time_limit));
          let st = wait_next_event [ Poll ] in
          Input (if st.keypressed then { st with key = read_key () } else st)))
    in
    let allow_submit = Option.is_none on_second in
    let result = loop ~next ~allow_skip ~allow_submit Drawing.empty false None in
    (result, !time_left)
  with Graphic_failure _ -> (Quit, 0.)

let get_timed_drawing = run_timed_drawing ~on_second:None

let get_live_drawing ~on_second =
  run_timed_drawing ~on_second:(Some on_second)

let show_result ~target ~guesses ~correct =
  let verdict = if correct then "Correct!" else "Not quite." in
  let guess_str =
    match guesses with [] -> "(none)" | gs -> String.concat ", " gs
  in
  show_text
    (Printf.sprintf "Target: %s - %s\nGuesses: %s  (press a key)" target verdict
       guess_str);
  try ignore (wait_next_event [ Key_pressed ]) with Graphic_failure _ -> ()
