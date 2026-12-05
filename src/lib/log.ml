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

let short_name src =
  let name = Logs.Src.name src in
  let prefix = "dotfiles." in
  if String.starts_with ~prefix name then
    String.drop_first (String.length prefix) name
  else name

let faint = Fmt.styled `Faint Fmt.string

let pp_header ppf (level, src) =
  pp_level ppf level;
  Format.fprintf ppf " %a" faint
    (Printf.sprintf "d%02d" (Domain.self () :> int));
  if not (Logs.Src.equal src Logs.default) then
    Format.fprintf ppf " %a" faint (short_name src);
  Format.pp_print_char ppf ' '

let reporter sink =
  let create_logger () =
    let buf = Buffer.create 512 in
    let fmt = Format.formatter_of_buffer buf in
    Fmt.set_style_renderer fmt (Fmt.style_renderer Format.err_formatter);
    { buf; fmt }
  in

  let logger_key = Domain.DLS.new_key create_logger in

  let report src level ~over k msgf =
    let logger = Domain.DLS.get logger_key in

    let k _ =
      Format.pp_print_flush logger.fmt ();
      let msg = Buffer.contents logger.buf in
      Buffer.reset logger.buf;
      Eio.Flow.copy_string msg sink;
      over ();
      k ()
    in

    msgf @@ fun ?header:_ ?tags:_ fmt ->
    Format.kfprintf k logger.fmt
      ("%a@[<v>" ^^ fmt ^^ "@]@.")
      pp_header (level, src)
  in
  { Logs.report }

let setup ?(level = Logs.Info) sink =
  Fmt_tty.setup_std_outputs ();
  Logs.set_reporter (reporter sink);
  Logs.set_level (Some level)
