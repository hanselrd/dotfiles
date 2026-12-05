type domain_logger = { buf : Buffer.t; fmt : Format.formatter }

let pp_level ppf level =
  let tag, (style : Fmt.style) =
    match level with
    | Logs.App -> ("APP", `Bold)
    | Logs.Error -> ("ERR", `Fg `Red)
    | Logs.Warning -> ("WRN", `Fg `Yellow)
    | Logs.Info -> ("INF", `Fg `Green)
    | Logs.Debug -> ("DBG", `Fg `Blue)
  in
  Fmt.styled style Fmt.string ppf tag

let exe_name = Atomic.make (Filename.basename Sys.executable_name)

let loc_tag : string option Logs.Tag.def =
  Logs.Tag.def "loc" Fmt.(option string)

let relative_source filename =
  let strip prefix =
    if String.starts_with ~prefix filename then
      Some (String.drop_first (String.length prefix) filename)
    else None
  in
  List.find_map strip [ "secrets/src/"; "src/" ] |> fun rel ->
  match rel with Some r when String.contains r '/' -> rel | _ -> None

let basename_of filename =
  let base = Filename.basename filename in
  match Filename.chop_suffix_opt ~suffix:".pp.ml" base with
  | Some stem -> stem ^ ".ml"
  | None -> base

let always_skipped = [ basename_of __FILE__ ]

let caller ?(skip = []) () =
  let skip = List.map basename_of skip in
  let slots =
    Printexc.get_callstack 32 |> Printexc.backtrace_slots
    |> Option.value ~default:[||]
  in
  Array.find_map
    (fun slot ->
      match Printexc.Slot.location slot with
      | Some { filename; line_number; _ } ->
          Option.bind (relative_source filename) (fun rel ->
              let b = basename_of filename in
              if List.mem b always_skipped || List.mem b skip then None
              else Some (Printf.sprintf "%s:%d" rel line_number))
      | None -> None)
    slots

let caller_tags ?skip () = Logs.Tag.(add loc_tag (caller ?skip ()) empty)
let faint = Fmt.styled `Faint Fmt.string

let pp_header ppf (level, loc) =
  pp_level ppf level;
  Format.fprintf ppf " %a" faint
    (Printf.sprintf "%s(d%02d)" (Atomic.get exe_name) (Domain.self () :> int));
  Option.iter (Format.fprintf ppf " %a" faint) loc;
  Format.pp_print_char ppf ' '

let reporter sink =
  let create_logger () =
    let buf = Buffer.create 512 in
    let fmt = Format.formatter_of_buffer buf in
    Format.pp_set_geometry fmt ~max_indent:120 ~margin:200;
    Fmt.set_style_renderer fmt (Fmt.style_renderer Format.err_formatter);
    { buf; fmt }
  in

  let logger_key = Domain.DLS.new_key create_logger in

  let report _src level ~over k msgf =
    let logger = Domain.DLS.get logger_key in

    let k _ =
      Format.pp_print_flush logger.fmt ();
      let msg = Buffer.contents logger.buf in
      Buffer.reset logger.buf;
      Eio.Flow.copy_string msg sink;
      over ();
      k ()
    in

    msgf @@ fun ?header:_ ?tags fmt ->
    let loc =
      match Option.bind tags (Logs.Tag.find loc_tag) with
      | Some loc -> loc
      | None -> caller ()
    in
    Format.kfprintf k logger.fmt
      ("%a@[<v>" ^^ fmt ^^ "@]@.")
      pp_header (level, loc)
  in
  { Logs.report }

let setup ?(level = Logs.Info) ?name sink =
  Option.iter (Atomic.set exe_name) name;
  Fmt_tty.setup_std_outputs ();
  Logs.set_reporter (reporter sink);
  Logs.set_level (Some level)
