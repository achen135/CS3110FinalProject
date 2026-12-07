(** The game window: a drawing area where the player sketches with the
    mouse, plus a text strip for prompts and results.

    This module is a thin layer over the [graphics] library. It translates
    mouse and keyboard events into calls on {!Drawing} and redraws the
    screen; it holds no game logic, so the rules for strokes, clearing and
    submitting can be tested through {!Drawing} without opening a window.

    Window layout: the drawing area occupies
    ([scale] * [Drawing.width]) x ([scale] * [Drawing.height]) pixels at the
    bottom-left. Each {!Drawing.point} is shown as a [scale] x [scale] block,
    and mouse positions are divided by [scale] before being recorded, so the
    window can be enlarged without changing drawing coordinates. A text strip
    of {!text_height} pixels sits above it, showing a draining time bar when
    a round is timed. Mouse positions in the text strip are clamped into the
    drawing area. While {!get_drawing} or {!get_timed_drawing} is running, the
    hovering mouse position is marked with a small ring.

    Controls while drawing:
    - hold the left mouse button and move: draw a stroke
    - [c]: clear the drawing
    - [u]: undo the last completed stroke
    - [Enter]: submit when manual submission is enabled and the drawing is nonempty
    - [Esc] or [q]: quit *)

val scale : int
(** On-screen magnification of the drawing area (2 means a 560x560 area
    for a 280x280 drawing). Change this to resize the window. *)

val text_height : int
(** Height in pixels of the text strip above the drawing area. *)

val open_window : unit -> unit
(** [open_window ()] opens the game window, sized
    ([scale] * [Drawing.width]) x ([scale] * [Drawing.height] + [text_height]).
    Must be called before any other function in this module.
    Raises [Graphics.Graphic_failure] if no display is available (for
    example, XQuartz not installed or not running on macOS). *)

val close_window : unit -> unit
(** [close_window ()] closes the game window. Does nothing if it is not
    open. *)

val render : ?cursor:Drawing.point -> Drawing.t -> unit
(** [render ?cursor d] clears the drawing area and draws every stroke of [d],
    connecting consecutive points of each stroke with line segments and
    rounding each joint. A single-point stroke is drawn as a dot. If [cursor]
    is given, a small ring marks that position. Repaints the text strip (and
    time bar, if any) with its current contents, but does not change them. *)

val show_text : string -> unit
(** [show_text s] replaces the contents of the text strip with [s], and
    clears any time bar left over from a timed round. *)

type emphasis = Neutral | Good | Bad
(** Visual tone for a {!show_screen} title: [Good] (green) for a success such
    as a correct guess, [Bad] (red) for a miss, [Neutral] (the normal text
    color) for everything else, such as a title screen or round prompt. *)

val show_screen :
  title:string -> ?emphasis:emphasis -> (string * bool) list -> unit
(** [show_screen ~title ?emphasis lines] clears the whole window and shows a
    bordered card centered on it: [title] as a headline, colored by
    [emphasis] (default [Neutral]), with [lines] as secondary text below it,
    one per list element. Each line is a [(text, bold)] pair; [bold] lines
    (for example, the score and points after a round) stand out from the
    rest. The title itself is always bold. Meant for screens between rounds
    — a title screen, a round's word prompt, its result, or the final
    summary — where {!render}'s drawing-area/text-strip split isn't needed.
    Does not wait for input; call {!Graphics.read_key} or similar
    afterward. *)

val get_drawing : prompt:string -> Drawing.t option
(** [get_drawing ~prompt] shows [prompt] in the text strip (e.g.
    ["Draw: cat   [Enter] submit  [c] clear"]), starts from an empty drawing,
    and runs the input loop until the player submits or quits.
    Returns [Some d] with the submitted, non-empty drawing [d], or [None] if
    the player quit (including closing the window). Any stroke in progress
    at submission is finished first. *)

type drawing_result =
  | Submitted of Drawing.t
  | Timed_out of Drawing.t
  | Skipped
  | Quit

val get_timed_drawing :
  prompt:(float -> string) ->
  allow_skip:bool ->
  time_limit:float ->
  drawing_result * float
(** Draw with the usual controls and a deadline in seconds. The prompt receives
    the displayed seconds remaining, rounded up. The text strip also shows a
    time bar draining from full to empty over [time_limit], turning amber and
    then red as time runs low. [S] skips if [allow_skip] is true. Expiry
    returns the drawing so far, including any stroke in progress. The second
    result is the time remaining when input ended. Closing the window returns
    [Quit]. The limit must be finite and positive. *)

val get_live_drawing :
  on_second:(Drawing.t -> bool) ->
  prompt:(float -> string) ->
  allow_skip:bool ->
  time_limit:float ->
  drawing_result * float
(** Like {!get_timed_drawing}, with manual submission disabled. Calls
    [on_second] on the current drawing once per elapsed second before the
    deadline. If it returns [true], the drawing is returned as [Submitted]. *)

val show_result : target:string -> guesses:string list -> correct:bool -> unit
(** [show_result ~target ~guesses ~correct] shows the round's outcome in
    the text strip: the target category, the guesses in ranked order (best
    first), and whether the round was won. Then it waits for any key press
    before returning, so the player can read it. [guesses] may be empty. *)
