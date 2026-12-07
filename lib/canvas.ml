open Graphics

let scale = 2
let text_height = 50
let pen_width = 4 * scale
let time_bar_height = 4

type layout = { width : int; height : int; side : int; x : int; y : int }

let window_size () = (size_x (), size_y ())

let layout () =
  let width, height = window_size () in
  let side = max 1 (min width (height - text_height)) in
  { width; height; side; x = (width - side) / 2;
    y = max 0 ((height - text_height - side) / 2) }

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
let redraw_screen = ref ignore

let open_window () =
  open_graph
    (Printf.sprintf " %dx%d" (Drawing.width * scale)
       ((Drawing.height * scale) + text_height));
  set_window_title "QuickSketch";
  auto_synchronize false;
  displayed_text := "";
  bar_fraction := None;
  redraw_screen := ignore

let close_window () = try close_graph () with Graphic_failure _ -> ()

let to_screen area (x, y) =
  (area.x + (x * area.side / Drawing.width),
   area.y + (y * area.side / Drawing.height))

let draw_stroke area stroke =
  match List.map (to_screen area) stroke with
  | [] -> ()
  | [ (x, y) ] -> fill_circle x y (pen_width / 2)
  | (x, y) :: rest as points ->
      moveto x y;
      List.iter (fun (x, y) -> lineto x y) rest;
      (* Segments alone leave visible notches at sharp turns at this pen
         width; a dot at every point rounds the joints. *)
      List.iter (fun (x, y) -> fill_circle x y (pen_width / 2)) points

let draw_cursor area point =
  let x, y = to_screen area point in
  set_color cursor_color;
  draw_circle x y ((pen_width / 2) + 3)

let time_bar_color fraction =
  if fraction > 0.5 then rgb 95 165 95
  else if fraction > 0.15 then rgb 215 165 60
  else rgb 195 75 70

let draw_time_bar area ~y fraction =
  let fraction = max 0. (min 1. fraction) in
  set_color (time_bar_color fraction);
  fill_rect area.x y (int_of_float (float_of_int area.side *. fraction))
    time_bar_height

(* Repaints the text strip from [displayed_text] and, if a timed round is
   active, the draining time bar above it. Centralized so every repaint
   (whether triggered by [render] or by a text/timer update) shows the same
   state instead of each caller tracking it separately. *)
let draw_strip area =
  let canvas_top = area.y + area.side in
  let bar_h =
    match !bar_fraction with Some _ -> time_bar_height | None -> 0
  in
  let content_top = canvas_top + text_height - bar_h in
  set_color strip_bg;
  fill_rect area.x (canvas_top + 1) area.side (text_height - 1);
  (match !bar_fraction with
  | None -> ()
  | Some f -> draw_time_bar area ~y:content_top f);
  set_color black;
  let lines = String.split_on_char '\n' !displayed_text in
  let _, line_h = text_size "Ag" in
  List.iteri
    (fun i line ->
      moveto (area.x + 8) (content_top - ((i + 1) * (line_h + 4)));
      draw_string line)
    lines

let render ?cursor d =
  let area = layout () in
  set_color canvas_bg;
  fill_rect 0 0 area.width area.height;
  set_color ink;
  set_line_width pen_width;
  List.iter (draw_stroke area) (Drawing.strokes d);
  set_line_width 1;
  set_color border_color;
  draw_rect area.x area.y (area.side - 1) area.side;
  (match cursor with Some p -> draw_cursor area p | None -> ());
  (* The pen can extend above the drawing area at its top edge. Repaint the
     prompt strip before presenting the completed frame. *)
  draw_strip area;
  synchronize ()

let show_text s =
  displayed_text := s;
  bar_fraction := None;
  draw_strip (layout ());
  synchronize ()

let show_timed_text s ~fraction =
  displayed_text := s;
  bar_fraction := Some fraction;
  draw_strip (layout ());
  synchronize ()

type emphasis = Neutral | Good | Bad

let emphasis_color = function
  | Neutral -> ink
  | Good -> good_color
  | Bad -> bad_color

let draw_screen ~title ~emphasis subtitle =
  let window_w, window_h = window_size () in
  set_color canvas_bg;
  fill_rect 0 0 window_w window_h;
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
  let box_x = (window_w - box_w) / 2 in
  let box_y = (window_h - box_h) / 2 in
  set_color strip_bg;
  fill_rect box_x box_y box_w box_h;
  set_color border_color;
  draw_rect box_x box_y (box_w - 1) (box_h - 1);
  let top = box_y + box_h - pad_y - line_h in
  List.iteri
    (fun i (line, bold) ->
      let w, _ = text_size line in
      let x = (window_w - w) / 2 in
      let y = top - (i * line_gap) in
      set_color (if i = 0 then emphasis_color emphasis else subtitle_color);
      moveto x y;
      draw_string line;
      if bold then (
        moveto (x + 1) y;
        draw_string line))
    lines;
  synchronize ()

let show_screen ~title ?(emphasis = Neutral) subtitle =
  let redraw () = draw_screen ~title ~emphasis subtitle in
  redraw_screen := redraw;
  redraw ()

let read_screen_key () =
  let rec wait previous_size =
    let status = wait_next_event [ Poll ] in
    let current_size = window_size () in
    if current_size <> previous_size then !redraw_screen ();
    if status.keypressed then read_key ()
    else (
      Unix.sleepf 0.02;
      wait current_size)
  in
  wait (window_size ())

type drawing_result =
  | Completed of Drawing.t
  | Timed_out of Drawing.t
  | Skipped
  | Quit

type drawing_event = Input of status | Deadline | Finish

let rec loop ~next ~allow_skip d down cursor previous_area =
  let continue = loop ~next ~allow_skip in
  match next d with
  | Deadline -> Timed_out (Drawing.end_stroke d)
  | Finish -> Completed (Drawing.end_stroke d)
  | Input st when st.keypressed -> (
      match st.key with
      | 'c' | 'C' ->
          render ?cursor Drawing.empty;
          continue (Drawing.clear d) st.button cursor (layout ())
      | 'u' | 'U' ->
          let d' = Drawing.undo_last_stroke d in
          render ?cursor d';
          continue d' st.button cursor (layout ())
      | ('s' | 'S') when allow_skip -> Skipped
      | '\027' | 'q' | 'Q' -> Quit
      | _ -> continue d down cursor previous_area)
  | Input st ->
      let area = layout () in
      let x = st.mouse_x - area.x and y = st.mouse_y - area.y in
      let p = (x * Drawing.width / area.side, y * Drawing.height / area.side) in
      let in_canvas =
        0 <= x && x < area.side && 0 <= y && y < area.side
      in
      let cursor' = if in_canvas then Some p else None in
      let d' =
        if area <> previous_area && down then Drawing.end_stroke d
        else
          match (st.button, down) with
          | true, false when in_canvas -> Drawing.start_stroke p d
          | true, true -> Drawing.add_point p d
          | false, true -> Drawing.end_stroke d
          | _ -> d
      in
      if d' != d || cursor' <> cursor || area <> previous_area then
        render ?cursor:cursor' d';
      continue d' st.button cursor' area

let get_drawing ~prompt =
  show_text prompt;
  render Drawing.empty;
  let next drawing =
    let status =
      wait_next_event [ Button_down; Button_up; Mouse_motion; Key_pressed ]
    in
    if
      status.keypressed && (status.key = '\r' || status.key = '\n')
      && not (Drawing.is_empty drawing)
    then Finish
    else Input status
  in
  try
    match loop ~next ~allow_skip:false Drawing.empty false None (layout ()) with
    | Completed drawing -> Some drawing
    | Timed_out _ | Skipped | Quit -> None
  with Graphic_failure _ -> None

let get_live_drawing ~on_second ~prompt ~allow_skip ~time_limit =
  if not (Float.is_finite time_limit && time_limit > 0.) then
    invalid_arg
      "Canvas.get_live_drawing: time_limit must be finite and positive";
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
        let guess_due = elapsed > !last_second in
        if guess_due then last_second := elapsed;
        if guess_due && on_second drawing then Finish
        else (
          if guess_due || seconds <> !shown then (
            shown := seconds;
            show_timed_text (prompt seconds) ~fraction:(seconds /. time_limit));
          let st = wait_next_event [ Poll ] in
          Input (if st.keypressed then { st with key = read_key () } else st)))
    in
    let result = loop ~next ~allow_skip Drawing.empty false None (layout ()) in
    (result, !time_left)
  with Graphic_failure _ -> (Quit, 0.)

let show_result ~target ~guesses ~correct =
  let verdict = if correct then "Correct!" else "Not quite." in
  let guess_str =
    match guesses with [] -> "(none)" | gs -> String.concat ", " gs
  in
  show_text
    (Printf.sprintf "Target: %s - %s\nGuesses: %s  (press a key)" target verdict
       guess_str);
  try ignore (wait_next_event [ Key_pressed ]) with Graphic_failure _ -> ()
