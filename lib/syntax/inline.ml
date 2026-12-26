open! Prelude
open Angstrom
open Parsers
open Conf
open Pos

(* TODO:
   1. Performance:
   `many` and `choice` together may affect performance, benchmarks are needed
*)

module Macro = struct
  type t =
    { name : string
    ; arguments : string list
    }
  [@@deriving yojson]
end

type emphasis =
  [ `Bold | `Italic | `Underline | `Strike_through | `Highlight ] * t list
[@@deriving yojson]

and footnote_reference =
  { id : int
  ; name : string
  ; definition : t list option [@default None]
  }
[@@deriving yojson]

and url =
  | File of string
  | Search of string
  | Complex of complex
  | Page_ref of string
  | Block_ref of string
  | Embed_data of string
[@@deriving yojson]

and complex =
  { protocol : string
  ; link : string
  }
[@@deriving yojson]

and link =
  { url : url
  ; label : t list
  ; title : string option [@default None]
  ; full_text : string
  ; metadata : string
  }
[@@deriving yojson]

(** {2 Cookies} *)

(** Cookies are a way to indicate the progress of a task.
    They can be of two form : percentage or absolute value *)
and stats_cookie =
  | Percent of int
  | Absolute of int * int  (** current, total *)
[@@deriving yojson]

and latex_fragment =
  | Inline of string
  | Displayed of string
[@@deriving yojson]

and clock_item =
  | Started of Timestamp.t
  | Stopped of Range.t

and timestamp =
  | Scheduled of Timestamp.t
  | Deadline of Timestamp.t
  | Date of Timestamp.t
  | Closed of Timestamp.t
  | Clock of clock_item
  | Range of Range.t
[@@deriving yojson]

(** {2 Inline call} *)
and inline_call =
  { program : string  (** The name of the block to call *)
  ; arguments : (string * string) list  (** The arguments to the block *)
  ; inside_headers : string option [@default None]
        (** The inside header arguments *)
  ; end_headers : string option [@default None]  (** The end header arguments *)
  }
(** See org's documentation for more information *)

and inline_source_block =
  { language : string  (** The language of the code block *)
  ; options : string  (** The options *)
  ; code : string  (** The code *)
  }

and t =
  | Emphasis of emphasis
  | Break_Line
  | Hard_Break_Line
  | Verbatim of string
  | Code of string
  | Tag of t list
  | Spaces of string
  | Plain of string
  | Link of link
  | Nested_link of Nested_link.t
  | Target of string
  | Subscript of t list
  | Superscript of t list
  | Footnote_Reference of footnote_reference
  | Cookie of stats_cookie
  | Latex_Fragment of latex_fragment
  | Macro of Macro.t
  | Entity of Entity.t
  | Timestamp of timestamp
  | Radio_Target of string
  | Export_Snippet of string * string
  | Inline_Source_Block of inline_source_block
  | Email of Email_address.t
  | Inline_Hiccup of string
  | Inline_Html of string
[@@deriving yojson]

and t_with_pos = t * pos_meta option

let t_with_pos_to_yojson (t_with_pos : t_with_pos) : Yojson.Safe.t =
  let t, pos = t_with_pos in
  let t_yojson = to_yojson t in
  match pos with
  | None -> t_yojson
  | Some pos' ->
    let pos_yojson = pos_meta_to_yojson pos' in
    `List [ t_yojson; pos_yojson ]

let t_with_pos_of_yojson (json : Yojson.Safe.t) =
  let ( >>= ), ( >|= ) = Ppx_deriving_yojson_runtime.(( >>= ), ( >|= )) in
  match json with
  | `List [ (`List _ as t); pos ] ->
    of_yojson t >>= fun t' ->
    pos_meta_of_yojson pos >|= fun pos' -> (t', Some pos')
  | `List _ as t -> of_yojson t >|= fun t' -> (t', None)
  | _ -> Result.Error "invalid_arg: Inline.t_with_pos_of_yojson"

type inner_state = { mutable last_plain_char : char option }

let quicklink_delims = [ '>' ] @ eol_chars
let inline_link_delims = [ '['; ']'; '<'; '>'; '{'; '}'; '('; ')' ] @ eol_chars
let email = Email_address.email >>| fun email -> Email email

let between ?(e = None) s =
  let end_s =
    match e with
    | None -> s
    | Some s -> s
  in
  let c = end_s.[0] in
  let not_match_chars = [ c; '\r'; '\n' ] in
  between_string s end_s
    (take_while1 (fun c ->
         if List.exists (fun d -> c = d) not_match_chars then
           false
         else
           true))

(* '=', '~' verbatim *)
let verbatim =
  between "=" >>= (fun s -> return (Verbatim s)) <?> "Inline verbatim"

let markdown_escape_backticks = string "``" *> end_string "``" (fun s -> Code s)

let code_aux_p c =
  between c
  >>= (fun s ->
        if String.length s > 0 then
          return (Code s)
        else
          fail "Empty code")
  <?> "Inline code"

let org_code = code_aux_p "~"
let md_code = code_aux_p "`" <|> markdown_escape_backticks

let code config =
  match config.format with
  | Org -> org_code
  | Markdown -> md_code

(* TODO: optimization *)
let org_plain_delims =
  [ '\\'; '_'; '^'; '['; '*'; '/'; '+'; '^'; '$'; '#' ] @ whitespace_chars

let markdown_plain_delims =
  [ '\\'; '_'; '^'; '['; '*'; '~'; '`'; '='; '$'; '#' ] @ whitespace_chars

(* Hot path: avoid List.mem per character. *)
let in_org_plain_delims = function
  | '\\'
  | '_'
  | '^'
  | '['
  | '*'
  | '/'
  | '+'
  | '$'
  | '#'
  | ' '
  | '\t'
  | '\n'
  | '\r'
  | '\012' ->
    true
  | _ -> false

let in_md_plain_delims = function
  | '\\'
  | '_'
  | '^'
  | '['
  | '*'
  | '~'
  | '`'
  | '='
  | '$'
  | '#'
  | ' '
  | '\t'
  | '\n'
  | '\r'
  | '\012' ->
    true
  | _ -> false

let in_plain_delims config c =
  match config.format with
  | Org -> in_org_plain_delims c
  | Markdown -> in_md_plain_delims c

let whitespaces = ws >>| fun spaces -> Plain spaces

let plain ?state config =
  let set_last_char s =
    Option.(
      state >>= fun st ->
      st.last_plain_char <- Some s.[String.length s - 1];
      return ())
    |> ignore
  in
  take_while1 (fun c -> non_eol c && not (in_plain_delims config c))
  >>| (fun s ->
        set_last_char s;
        Plain s)
  <|> ( ws >>| fun s ->
        set_last_char s;
        Plain s )
  <|> ( char '\\' *> satisfy is_md_escape_char >>| fun c ->
        let s = String.make 1 c in
        set_last_char s;
        Plain ("\\" ^ s) )
  <|> ( any_char >>= fun c ->
        if in_plain_delims config c then (
          let s = String.make 1 c in
          set_last_char s;
          return (Plain s)
        ) else
          fail "plain" )

let concat_plains_without_pos (l : t list) =
  let flush acc parts_rev =
    match parts_rev with
    | [] -> acc
    | [ part ] -> Plain part :: acc
    | _ ->
      let parts = List.rev parts_rev in
      let length = List.fold_left (fun n part -> n + String.length part) 0 parts in
      let buffer = Buffer.create length in
      List.iter (Buffer.add_string buffer) parts;
      Plain (Buffer.contents buffer) :: acc
  in
  let rec loop acc parts_rev rest =
    match rest with
    | Plain part :: tail -> loop acc (part :: parts_rev) tail
    | item :: tail ->
      let acc = flush acc parts_rev in
      loop (item :: acc) [] tail
    | [] -> flush acc parts_rev
  in
  loop [] [] l |> List.rev

let concat_plains (l : t_with_pos list) =
  let flush acc parts_rev =
    match parts_rev with
    | [] -> acc
    | [ item ] -> item :: acc
    | _ ->
      let parts = List.rev parts_rev in
      let plain_part = function
        | Plain part, _ -> part
        | _ -> invalid_arg "concat_plains internal non-plain item"
      in
      let length =
        List.fold_left (fun n item -> n + String.length (plain_part item)) 0 parts
      in
      let buffer = Buffer.create length in
      List.iter (fun item -> Buffer.add_string buffer (plain_part item)) parts;
      let first_pos = snd (List.hd parts) in
      let last_pos = snd (List.hd (List.rev parts)) in
      let pos =
        match first_pos, last_pos with
        | Some { start_pos; _ }, Some { end_pos; _ }
          when List.for_all (fun (_, pos) -> Option.is_some pos) parts ->
          Some { start_pos; end_pos }
        | _ -> None
      in
      (Plain (Buffer.contents buffer), pos) :: acc
  in
  let rec loop acc parts_rev rest =
    match rest with
    | (Plain _, _) as item :: tail -> loop acc (item :: parts_rev) tail
    | item :: tail ->
      let acc = flush acc parts_rev in
      loop (item :: acc) [] tail
    | [] -> flush acc parts_rev
  in
  loop [] [] l |> List.rev

let underline_emphasis_delims =
  [ '!'
  ; '"'
  ; '#'
  ; '$'
  ; '%'
  ; '&'
  ; '\''
  ; '('
  ; ')'
  ; '*'
  ; '+'
  ; ','
  ; '-'
  ; '.'
  ; '/'
  ; ':'
  ; ';'
  ; '<'
  ; '='
  ; '>'
  ; '?'
  ; '@'
  ; '['
  ; '\\'
  ; ']'
  ; '^'
  ; '_'
  ; '`'
  ; '{'
  ; '|'
  ; '}'
  ; '~'
  ]
  @ whitespace_chars

let is_left_flanking_delimiter_run pattern =
  unsafe_lookahead @@ (string pattern *> not_one_of whitespace_chars)

let md_em_parser ?(nested = false) ?(include_md_code = true) pattern typ =
  let pattern_c = pattern.[0] in
  let stop_chars = pattern_c :: whitespace_chars in
  (* inline code has higher precedence than any other inline constructs
     except HTML tags and autolinks *)
  let stop_chars_include_inline_code_delim =
    if include_md_code then
      '`' :: stop_chars
    else
      stop_chars
  in
  let char_before_pattern = ref None in
  let set_char_before_pattern t =
    match t with
    | Plain s -> char_before_pattern := Some String.(get s (length s - 1))
    | Code _ -> char_before_pattern := Some '`'
    | _ -> char_before_pattern := None
  in
  let non_whitespace_choices =
    choice
      [ ( take_while1_include_backslash stop_chars_include_inline_code_delim
            (fun c -> not @@ List.mem c stop_chars_include_inline_code_delim)
        >>| fun s ->
          set_char_before_pattern (Plain s);
          Plain s )
      ; (if include_md_code then (
           md_code >>| fun t ->
           set_char_before_pattern t;
           t
         ) else
           fail "continue")
      ; ( take_while1_include_backslash stop_chars (fun c ->
              not @@ List.mem c stop_chars)
        >>| fun s ->
          set_char_before_pattern (Plain s);
          Plain s )
      ; ( peek_string (String.length pattern) >>= fun s ->
          if s = pattern then
            fail "non_whitespace_choices"
          else
            any_char_string >>| fun s ->
            set_char_before_pattern (Plain s);
            Plain s )
      ; ( ( unsafe_lookahead (string pattern *> any_char)
          >>= fun following_char ->
            match (pattern_c, !char_before_pattern, following_char) with
            | '_', Some c, _ when List.mem c whitespace_chars -> string pattern
            | '_', _, fc when not (List.mem fc underline_emphasis_delims) ->
              string pattern
            | _, Some c, _ when List.mem c whitespace_chars -> string pattern
            | _, _, _ -> fail "finish" )
        >>| fun s ->
          set_char_before_pattern (Plain s);
          Plain s )
      ]
  in
  let whitespace_choice =
    take_while1 (fun c -> List.mem c whitespace_chars) >>| fun s ->
    set_char_before_pattern (Plain s);
    Plain s
  in
  is_left_flanking_delimiter_run pattern
  *> (between_string pattern pattern
     @@ fix (fun m ->
            List.cons <$> non_whitespace_choices <*> m
            <|> ((fun ws nws l -> ws :: nws :: l)
                <$> whitespace_choice <*> non_whitespace_choices <*> m)
            <|> (List.cons <$> non_whitespace_choices <*> return [])
            <|> ((fun ws nws l -> ws :: nws :: l)
                <$> whitespace_choice <*> non_whitespace_choices <*> return []))
     )
  >>| fun l ->
  if nested then
    Emphasis (`Italic, [ Emphasis (`Bold, concat_plains_without_pos l) ])
  else
    Emphasis (typ, concat_plains_without_pos l)

let org_em_parser = md_em_parser ~include_md_code:false

(* TODO: html tags support *)
(* <ins></ins> *)
(* let underline =    *)

let underline_emphasis_delims_lookahead =
  unsafe_lookahead @@ (one_of underline_emphasis_delims *> return ())
  <|> end_of_input

let org_italic_emphasis_delims_lookahead = underline_emphasis_delims_lookahead

let org_strike_through_emphasis_delims_lookahead =
  underline_emphasis_delims_lookahead

let underline_emphasis_delims_backward state =
  let open Option in
  state
  >>= (fun st ->
        st.last_plain_char >>= fun c ->
        if List.mem c underline_emphasis_delims then
          return true
        else
          return false)
  |> default true

let org_italic_emphasis_delims_backward = underline_emphasis_delims_backward

let org_strike_through_emphasis_delims_backward =
  underline_emphasis_delims_backward

let markdown_emphasis ?state () =
  peek_char_fail >>= function
  | '*' ->
    choice
      [ md_em_parser ~nested:true "***" `Bold
      ; md_em_parser "**" `Bold
      ; md_em_parser "*" `Italic
      ]
  | '_' ->
    if underline_emphasis_delims_backward state then
      choice
        [ md_em_parser ~nested:true "___" `Bold
          <* underline_emphasis_delims_lookahead
        ; md_em_parser "__" `Bold <* underline_emphasis_delims_lookahead
        ; md_em_parser "_" `Italic <* underline_emphasis_delims_lookahead
        ]
    else
      fail "markdown_underline_emphasis"
  | '~' -> md_em_parser "~~" `Strike_through
  | '^' -> md_em_parser "^^" `Highlight
  | '=' -> md_em_parser "==" `Highlight
  | _ -> fail "Inline emphasis"

let org_emphasis ?state () =
  peek_char_fail >>= function
  | '*' -> org_em_parser "*" `Bold
  | '_' ->
    if underline_emphasis_delims_backward state then
      org_em_parser "_" `Underline <* underline_emphasis_delims_lookahead
    else
      fail "org_underline_emphasis"
  | '/' ->
    if org_italic_emphasis_delims_backward state then
      org_em_parser "/" `Italic <* org_italic_emphasis_delims_lookahead
    else
      fail "org_italic_emphasis"
  | '+' ->
    if org_strike_through_emphasis_delims_backward state then
      org_em_parser "+" `Strike_through
      <* org_strike_through_emphasis_delims_lookahead
    else
      fail "org_strike_through_emphasis"
  | '^' -> org_em_parser "^^" `Highlight
  | _ -> fail "Inline emphasis"

let emphasis ?state config =
  match config.format with
  | Org -> org_emphasis ?state ()
  | Markdown -> markdown_emphasis ?state ()

let org_hard_breakline = string "\\" <* eol

let hard_breakline =
  choice [ org_hard_breakline; Markdown_line_breaks.parse ] >>= fun _ ->
  return Hard_Break_Line

let breakline = eol >>= fun _ -> return Break_Line

let radio_target =
  between_string "<<<" ">>>"
    ( take_while1 (function
        | '>'
        | '\r'
        | '\n' ->
          false
        | _ -> true)
    >>= fun s -> return @@ Radio_Target s )

let target =
  between_string "<<" ">>"
    ( take_while1 (function
        | '>'
        | '\r'
        | '\n' ->
          false
        | _ -> true)
    >>= fun s -> return @@ Target s )

(* \alpha, \alpha{} *)
let entity =
  char '\\' *> take_while1 is_letter <* optional (string "{}") >>| fun s ->
  try
    let entity = Entity.find s in
    Entity entity
  with
  | Not_found -> Plain s

(* FIXME: nested emphasis not working *)
(* foo_bar, foo_{bar}, foo^bar, foo^{bar} *)
let gen_script config s f =
  let is_markdown = Conf.is_markdown config in
  let p1 =
    if is_markdown then
      fail "markdown subscript with only _"
    else
      string s *> take_while1 (fun c -> non_space c)
  in
  let p =
    many1 (choice [ emphasis config; plain config; whitespaces; entity ])
  in
  string (s ^ "{") *> take_while1 (fun c -> non_eol c && c <> '}')
  <* char '}' <|> p1
  >>| fun s ->
  match parse_string ~consume:All p s with
  | Ok result -> f @@ concat_plains_without_pos result
  | Error _e -> f [ Plain s ]

let subscript config = gen_script config "_" (fun x -> Subscript x)
let superscript config = gen_script config "^" (fun x -> Superscript x)

(*
   1. $content$, TeX delimiters for inline math.
   2. \( content \), LaTeX delimiters for inline math.
   3. $$content$$, TeX delimiters for displayed math.
   4. \[ content \], LaTeX delimiters for displayed math.

   If $a^2=b$ and \( b=2 \), then the solution must be
   either $$ a=+\sqrt{2} $$ or \[ a=-\sqrt{2} \].

*)
(*
   latex block.

   \begin{equation}
   x=\sqrt{b}
   \end{equation}

*)
let latex_fragment _config =
  any_char >>= function
  | '$' -> (
    any_char >>= fun c ->
    if c == '$' then
      (* displayed math *)
      take_while (fun x -> x <> '$' && x <> '\r' && x <> '\n') <* string "$$"
      >>| fun s -> Latex_Fragment (Displayed s)
    else if c == ' ' then
      fail "inline math shouldn't start with a space"
    else
      (* inline math *)
      take_while (fun x -> x <> '$' && x <> '\r' && x <> '\n') <* char '$'
      >>= fun s ->
      match last_char s with
      | Some ' '
      | Some '('
      | Some '['
      | Some '{' ->
        fail "inline math shouldn't end with a space, (, [, {"
      | _ -> return @@ Latex_Fragment (Inline (String.make 1 c ^ s)))
  | '\\' -> (
    any_char >>= function
    | '[' ->
      (* displayed math *)
      end_string "\\]" (fun s -> Latex_Fragment (Displayed s))
    | '(' ->
      (* inline math *)
      end_string "\\)" (fun s -> Latex_Fragment (Inline s))
    | _ -> fail "latex fragment \\")
  | _ -> fail "latex fragment"

(* {:width 200 :height 200} *)
let metadata =
  between ~e:(Some "}") "{"
  >>= (fun s -> return ("{" ^ s ^ "}"))
  <|> string "{}" <|> return ""

(* ASCII punctuation stripped from bare-URL ends when followed by a delimiter.
   CJK punctuation never belongs in a bare URL and always terminates it. *)
let url_ascii_end_punct = [ ','; ';'; '.'; '!'; '?' ]
let url_cjk_end_punct = [ "，"; "。"; "；"; "！"; "？"; "、"; "：" ]

(* RFC 3986 section 3.1: scheme = ALPHA *( ALPHA / DIGIT / "+" / "-" / "." ).
   Keep digits allowed on the first character for backwards compatibility. *)
let is_scheme_char c = is_letter_or_digit c || c = '+' || c = '-' || c = '.'

let scheme_name =
  let first = satisfy is_letter_or_digit in
  let rest = take_while is_scheme_char in
  lift2 (fun c s -> String.make 1 c ^ s) first rest

let link_inline =
  (* Fail fast on ordinary words: require scheme:// without consuming. *)
  let protocol_part = scheme_name <* string "://" in
  let before_path_delim c =
    is_space_eol c
    || List.mem c inline_link_delims
    || c = '/' || c = '?' || c = '#'
  in
  let before_path_normal c =
    non_space c
    && (not (before_path_delim c))
    && not (List.mem c url_ascii_end_punct)
  in
  (* Host/authority: allow mid-host '.' etc., but drop trailing ASCII punct and
     always stop before CJK punctuation (multi-byte, so not in char lists). *)
  let before_path_part =
    let atom =
      take_while1_until_strings url_cjk_end_punct before_path_normal
      <|> ( take_while1 (fun c -> List.mem c url_ascii_end_punct) >>= fun ps ->
            peek_string_one_of url_cjk_end_punct *> fail "url trail"
            <|> (peek_char >>= function
                 | None -> fail "url trail"
                 | Some c when before_path_delim c -> fail "url trail"
                 | Some _ -> return ps) )
    in
    fix (fun m ->
        List.cons <$> atom <*> m <|> (List.cons <$> atom <*> return []))
    >>| String.concat ""
  in
  let remaining_part =
    (fun c remain -> String.make 1 c ^ remain)
    <$> choice [ char '/'; char '?'; char '#' ]
    <*> string_contains_balanced_brackets
          ~excluded_ending_chars:url_ascii_end_punct
          ~excluded_ending_strings:url_cjk_end_punct
          [ ('(', ')'); ('[', ']') ]
          (space_chars @ eol_chars)
    <|> return ""
  in
  unsafe_lookahead (scheme_name *> string "://")
  *> lift3
       (fun protocol before_path remain ->
         Link
           { label = [ Plain (protocol ^ "://" ^ before_path ^ remain) ]
           ; url = Complex { protocol; link = before_path ^ remain }
           ; title = None
           ; full_text = protocol ^ "://" ^ before_path ^ remain
           ; metadata = ""
           })
       protocol_part before_path_part remaining_part

let quick_link_aux =
  let protocol_part_and_slashes =
    both (scheme_name <* string ":") (optional (string "//"))
  in
  let link_part =
    take_while1 (fun c -> non_space c && not (List.mem c quicklink_delims))
  in
  lift2
    (fun (protocol, slashes) link ->
      let slashes' = Option.default "" slashes in
      Link
        { label = [ Plain (protocol ^ ":" ^ slashes' ^ link) ]
        ; url = Complex { protocol; link }
        ; title = None
        ; full_text = protocol ^ ":" ^ slashes' ^ link
        ; metadata = ""
        })
    protocol_part_and_slashes link_part

let quick_link = between_char '<' '>' quick_link_aux

(* [[url][label]] *)
let org_link_1 config =
  let url_part =
    string "[[" *> take_while1_include_backslash [ ']' ] (fun c -> c <> ']')
    >>= fun url_part -> string "][" *> return url_part
  in
  let label_part_choices =
    choice
      [ take_while1_include_backslash [ '['; ']' ] (fun c ->
            non_eol c && (not @@ List.mem c [ '['; ']' ]))
      ; ( peek_char >>= fun c ->
          match c with
          | None -> fail "not link"
          | Some '[' ->
            string_contains_balanced_brackets ~escape_chars:[ '['; ']' ]
              [ ('[', ']') ]
              []
          | Some ']' ->
            peek_string 2 >>= fun s ->
            if s = "]]" then
              fail "finish"
            else
              any_char_string
          | Some _ -> any_char_string )
      ]
  in
  let label_part =
    fix (fun m -> List.cons <$> label_part_choices <*> m <|> return [])
    <* string "]]" >>| String.concat ""
  in
  (* let label_part = take_while (fun c -> c <> ']') <* string "]]" in *)
  lift3
    (fun url_text label_text metadata ->
      let url =
        if String.length url_text > 5 && String.sub url_text 0 5 = "file:" then
          File url_text
        else if label_text = "" then
          Search url_text
        else
          try
            Scanf.sscanf url_text "%[^:]:%[^\n]" (fun protocol link ->
                let link' =
                  if String.length link < 2 then
                    link
                  else if String.sub link 0 2 = "//" then
                    String.sub link 2 (String.length link - 2)
                  else
                    link
                in
                Complex { protocol; link = link' })
          with
          | _ -> Search url_text
      in
      let parser =
        many1
          (choice
             [ emphasis config
             ; latex_fragment config
             ; entity
             ; code config
             ; subscript config
             ; superscript config
             ; plain config
             ; whitespaces
             ])
      in
      let label =
        match parse_string ~consume:All parser label_text with
        | Ok result -> concat_plains_without_pos result
        | Error _e -> [ Plain label_text ]
      in
      let title = None in
      let full_text =
        let label_s =
          Option.map_default
            (function
              | Plain s -> s
              | _ -> "")
            "" (List.nth_opt label 0)
        in
        Printf.sprintf "[[%s][%s]]%s" url_text label_s metadata
      in
      Link { label; url; title; full_text; metadata })
    url_part label_part metadata

(* [[link]]
   same syntax as page-reference,
   but need to distinguish types based on link-content *)
let org_link_2 =
  page_ref_ignore_bracket >>| fun s ->
  let url =
    if String.length s > 5 && String.sub s 0 5 = "file:" then
      File s
    else
      try
        Scanf.sscanf s "%[^:]://%[^\n]" (fun protocol link ->
            Complex { protocol; link })
      with
      | _ -> Page_ref s
  in
  let full_text = Printf.sprintf "[[%s]]" s in
  let label =
    match url with
    | Page_ref _ -> [ Plain "" ]
    | _ -> [ Plain s ]
  in
  Link { label; url; title = None; full_text; metadata = "" }

let org_link config = org_link_1 config <|> org_link_2

(* helper for markdown_link and markdown_image *)
let link_url_part =
  string_contains_balanced_brackets ~escape_chars:[ '('; ')' ]
    [ ('(', ')') ]
    eol_chars
  >>= fun s ->
  let len = String.length s in
  char ')' *> return s
  <|>
  if len > 0 && s.[len - 1] = ')' then
    return @@ String.sub s 0 (len - 1)
  else
    fail "link_url_part"

let label_part_delims = [ '`'; '['; ']' ]

let label_part_choices =
  choice
    [ ( take_while1_include_backslash [ '['; ']' ] (fun c ->
            non_eol c && (not @@ List.mem c label_part_delims))
      >>| fun s -> Plain s )
    ; ( peek_char >>= fun c ->
        match c with
        | None -> fail "finish"
        | Some '`' -> md_code <|> (any_char_string >>| fun s -> Plain s)
        | Some '\\' -> any_char *> any_char_string >>| fun c -> Plain ("\\" ^ c)
        | Some '[' ->
          page_ref
          <|> string_contains_balanced_brackets ~escape_chars:[ '['; ']' ]
                [ ('[', ']') ]
                []
          >>| fun s -> Plain s
        | Some ']' -> fail "not link"
        | Some c when is_eol c -> fail "finish"
        | Some _ -> any_char_string >>| fun s -> Plain s )
    ]

let label_part =
  string "[]("
  >>| (fun _ -> ([ Plain "" ], ""))
  <|> ( between_string "[" "]("
      @@ fix (fun m -> List.cons <$> label_part_choices <*> m <|> return [])
      >>| fun l ->
        ( concat_plains_without_pos l
        , List.map
            (function
              | Plain s -> s
              | Code s -> "`" ^ s ^ "`"
              | _ -> "")
            l
          |> String.concat "" ) )

(* return ((type, url), title option) *)
let link_url_part_inner =
  let url_part =
    both (return `Block_ref_link) block_ref
    <|> both (return `Other_link1)
          (char '<'
           *> take_while1_include_backslash [ '<'; '>' ] (fun c ->
                  not (List.mem c [ '<'; '>' ]))
          <* char '>')
    <|> both (return `Other_link2)
          (take_while1 (fun c -> non_space_eol c && c <> '['))
    <|> both (return `Page_ref_link) page_ref
    <|> ( peek_char >>= fun c ->
          match c with
          | None -> fail "url1"
          | Some ' ' -> fail "url2"
          | Some _ -> both (return `Other_link2) any_char_string )
  in
  both
    ( fix (fun m ->
          List.cons <$> url_part <*> m <|> (List.cons <$> url_part <*> return []))
    >>= fun l ->
      if List.length l = 1 then
        let tp = fst (List.hd l) in
        let value = snd (List.hd l) in
        if tp = `Other_link2 || tp = `Other_link1 then
          return (`Other_link, value)
        else
          return (tp, value)
      else if List.exists (fun tp -> tp = `Other_link1) (List.map fst l) then
        fail "link_url_part_inner1"
      else
        return (`Other_link, String.concat "" (List.map snd l)) )
    (spaces
    *> (char '"'
        *> (take_while1_include_backslash [ '"' ] (fun c -> c <> '"')
           >>| Option.some)
       <* char '"'
       <|> any_char *> fail "link_url_part_inner2"
       <|> end_of_input *> return None))

(* link *)
(* 1. [label](url)
   2. [label](url "title"), for example:
      My favorite search engine is [Duck Duck Go](https://duckduckgo.com "The best search engine for privacy"
   3. [label](<url contains spaces>)).
*)
(* TODO: URI encode *)
let markdown_link config =
  lift3
    (fun (label_t, label_text) url_text metadata ->
      let link_type, url, title =
        match
          Angstrom.parse_string ~consume:All link_url_part_inner url_text
        with
        | Ok ((link_type, url), title) -> (link_type, url, title)
        | Error _ -> (`Other_link, url_text, None)
      in
      let url = String.trim url in
      let lowercased_url = String.lowercase_ascii url in
      let url =
        match link_type with
        | `Block_ref_link ->
          Block_ref (String.sub url 2 (String.length url - 4))
        | `Page_ref_link -> Page_ref (String.sub url 2 (String.length url - 4))
        | `Other_link -> (
          try
            Scanf.sscanf url "%[^:]://%[^\n]" (fun protocol link ->
                let link' =
                  if String.length link < 2 then
                    link
                  else if String.sub link 0 2 = "//" then
                    String.sub link 2 (String.length link - 2)
                  else
                    link
                in
                Complex { protocol; link = link' })
          with
          | _ ->
            if
              String.length url > 3
              && (ends_with lowercased_url ".md"
                 || ends_with lowercased_url ".markdown")
            then
              File url
            else
              Search url)
        | _ -> failwith "unreachable"
      in
      let parser =
        many1
          (choice
             [ emphasis config
             ; latex_fragment config
             ; entity
             ; code config
             ; subscript config
             ; superscript config (* ; plain config
                                   * ; whitespaces *)
             ])
      in
      let label =
        List.map
          (function
            | Plain s as e -> (
              match parse_string ~consume:All parser s with
              | Ok r -> r
              | Error _ -> [ e ])
            | s -> [ s ])
          label_t
        |> List.concat |> concat_plains_without_pos
      in
      let full_text =
        Printf.sprintf "[%s](%s)%s" label_text url_text metadata
      in
      Link { label; url; title; full_text; metadata })
    label_part link_url_part metadata

let markdown_link_or_page_ref config =
  page_ref
  >>| (fun s ->
        let inner_s = String.sub s 2 (String.length s - 4) in
        Link
          { url = Page_ref inner_s
          ; label = [ Plain "" ]
          ; title = None
          ; full_text = s
          ; metadata = ""
          })
  <|> markdown_link config

let link config =
  match config.format with
  | Conf.Org -> org_link config
  | Conf.Markdown -> markdown_link_or_page_ref config

(* page reference *)

let nested_link config = Nested_link.parse config >>| fun s -> Nested_link s

let nested_link_or_link config =
  match config.format with
  | Conf.Org -> org_link_1 config <|> nested_link config <|> org_link_2
  | Conf.Markdown -> nested_link config <|> markdown_link_or_page_ref config

let nested_emphasis ?state config =
  let rec aux_nested_emphasis = function
    | Plain s -> Plain s
    | Emphasis (`Italic, [ Emphasis (`Bold, _) ]) as e -> e
    | Emphasis (typ, l) ->
      let parser =
        many1
          (choice
             [ emphasis config
             ; subscript config
             ; superscript config
             ; nested_link_or_link config
               (* ; link config
                * ; nested_link config *)
             ; plain config
             ])
      in
      Emphasis
        ( typ
        , List.map
            (function
              | Plain s as e -> (
                match parse_string ~consume:All parser s with
                | Ok [ Plain _ ] -> [ e ]
                | Ok result -> List.map aux_nested_emphasis result
                | Error _error -> [ e ])
              | s -> [ s ])
            l
          |> List.concat |> concat_plains_without_pos )
    | Subscript _ as s -> s
    | Superscript _ as s -> s
    | Link _ as l -> l
    | Nested_link _ as nl -> nl
    | _ -> failwith "nested_emphasis"
  in
  emphasis ?state config >>= fun e -> return (aux_nested_emphasis e)

let statistics_cookie =
  between_char '[' ']'
    (take_while1 (fun c ->
         if c = '/' || c = '%' || is_digit c then
           true
         else
           false))
  >>= fun s ->
  try
    let cookie = Scanf.sscanf s "%d/%d" (fun n n' -> Absolute (n, n')) in
    return (Cookie cookie)
  with
  | _ -> (
    try
      let cookie = Scanf.sscanf s "%d%%" (fun n -> Percent n) in
      return (Cookie cookie)
    with
    | _ -> fail "statistics_cookie")

(*
   Define: #+MACRO: demo =$1= ($1)
   {{{demo arg1, arg2, ..., argn}}}
*)
let macro_name = take_while1 (fun c -> c <> '}' && c <> '(' && c <> ' ')

let macro_arg config =
  Nested_link.parse config
  >>| (fun l -> l.content)
  <|> page_ref
  <|> ( string "((" *> take_while1 (fun c -> c <> ')') <* string "))"
      >>| fun s -> "((" ^ s ^ "))" )
  <|> ( char '"' *> take_while1_include_backslash [ '"' ] (fun c -> c <> '"')
      <* char '"'
      >>| fun s -> "\"" ^ s ^ "\"" )
  <|> take_while1 (fun c -> not @@ List.mem c [ ',' ])

let macro_args config =
  let args_p =
    sep_by (char ',') (optional spaces *> macro_arg config <* optional spaces)
  in
  optional spaces *> args_p

let macro config =
  if config.inline_skip_macro then
    fail "skipped_macro"
  else
    let p =
      take_while1 (function
        | '}'
        | '\r'
        | '\n' ->
          false
        | _ -> true)
      >>= fun s ->
      match parse_string ~consume:Prefix macro_name s with
      | Ok name -> (
        let l = String.length s in
        let args = String.sub s (String.length name) (l - String.length name) in
        if String.length args == 0 then
          return (Macro { name; arguments = [] })
        else
          match parse_string (macro_args config) ~consume:All args with
          | Ok arguments -> return (Macro { name; arguments })
          | Error e -> fail e)
      | Error _e -> fail "macro name"
    in
    between_string "{{{" "}}}" p <|> between_string "{{" "}}" p

let date_time close_char ~active typ =
  let open Timestamp in
  let space = satisfy is_space in
  let non_spaces = take_while1 (fun c -> non_space c && c <> close_char) in
  let date_parser = non_spaces <* space >>| fun s -> parse_date s in
  let day_name_parser = letters in
  (* time_or_repeat_1 *)
  let tr1_parser = optional (space *> non_spaces) in
  (* time_or_repeat_2 *)
  let tr2_parser = optional (space *> non_spaces) in
  date_parser >>= function
  | None -> fail "date parser"
  | Some date ->
    lift3
      (fun wday time_or_repeat tr2 ->
        let date, time, repetition =
          match time_or_repeat with
          | None -> (date, None, None)
          | Some s -> (
            match tr2 with
            | None -> (
              match s.[0] with
              | ('+' | '.') as c ->
                (* repeat *)
                repetition_parser s date None c
              | _ ->
                (* time *)
                let time = parse_time s in
                (date, time, None))
            | Some s' ->
              let time = parse_time s in
              repetition_parser s' date time s'.[0])
        in
        match typ with
        | "Scheduled" ->
          Timestamp (Scheduled { date; wday; time; repetition; active })
        | "Deadline" ->
          Timestamp (Deadline { date; wday; time; repetition; active })
        | "Closed" ->
          Timestamp (Closed { date; wday; time; repetition; active })
        | "Clock" ->
          Timestamp (Clock (Started { date; wday; time; repetition; active }))
        | _ -> Timestamp (Date { date; wday; time; repetition; active }))
      day_name_parser tr1_parser tr2_parser
    <* char close_char

(* DEADLINE: <2018-10-16 Tue>
   DEADLINE: <2008-02-10 Sun +1w>
   DEADLINE: <2008-02-10 Sun ++1w> (* still Sunday, forget old ones *)
   DEADLINE: <2005-11-01 Tue .+1m> (* from today, not exactly Tuesday *)
   <2018-10-16 Tue 21:20>
   <2007-05-16 Wed 12:30 +1w>

   Not supported:
   range_1: 2006-11-02 Thu 20:00-22:00
*)

let general_timestamp =
  let active_parser typ = date_time '>' ~active:true typ in
  let closed_parser typ = date_time ']' ~active:false typ in
  let parse rest typ =
    (* scheduled *)
    string_ci rest *> ws *> any_char >>= function
    | '<' -> active_parser typ
    | '[' -> closed_parser typ
    | _ -> fail "general_timestamp"
  in
  spaces *> any_char >>= fun c ->
  let c = Char.uppercase_ascii c in
  match c with
  | '<' -> active_parser "Date"
  | '[' -> closed_parser "Date"
  | 'S' -> parse "CHEDULED:" "Scheduled"
  | 'C' -> (
    Angstrom.take 3 >>= function
    | "LOS" -> parse "ED:" "Closed"
    | "LOC" -> parse "K:" "Clock"
    | _ -> fail "general_timestamp C")
  | 'D' -> parse "EADLINE:" "Deadline"
  | _ -> fail "general_timestamp"

(* example: <2004-08-23 Mon>--<2004-08-26 Thu> *)
(* clock:
 *** Clock Started
     CLOCK: [2018-09-25 Tue 13:49]

 *** DONE Clock stopped
    CLOSED: [2018-09-25 Tue 13:51]
    CLOCK: [2018-09-25 Tue 13:50] *)
let range =
  let extract_time t =
    match t with
    | Timestamp t -> (
      match t with
      | Date t
      | Scheduled t
      | Deadline t
      | Closed t ->
        t
      | _ -> failwith "illegal timestamp")
    | _ -> failwith "illegal timestamp"
  in
  lift3
    (fun clock t1 t2 ->
      let t1 = extract_time t1 in
      let t2 = extract_time t2 in
      if clock = Some "CLOCK" then
        Timestamp (Clock (Stopped { start = t1; stop = t2 }))
      else
        Timestamp (Range { start = t1; stop = t2 }))
    (spaces *> optional (letters <* char ':') <* spaces)
    (general_timestamp <* string "--")
    general_timestamp

let timestamp = range <|> general_timestamp

let markdown_embed_image =
  char '!'
  *> lift3
       (fun (label, label_s) data metadata ->
         Link
           { url = Embed_data data
           ; label
           ; title = None
           ; full_text = Printf.sprintf "![%s](%s)%s" label_s data metadata
           ; metadata
           })
       label_part
       ( string "data:" >>= fun s ->
         take_while1 (fun c -> c <> ')') <* char ')' >>| fun s2 -> s ^ s2 )
       metadata

let markdown_image config =
  markdown_embed_image
  <|> ( char '!' *> markdown_link config >>= fun t ->
        match t with
        | Link link ->
          return @@ Link { link with full_text = "!" ^ link.full_text }
        | _ -> return t )

let export_snippet =
  let name = take_while1 (fun c -> non_space_eol c && c <> ':') in
  let content =
    take_while1 (function
      | '@' -> false
      | '\r'
      | '\n' ->
        false
      | _ -> true)
  in
  between_string "@@" "@@"
    (lift2
       (fun name content -> Export_Snippet (name, content))
       (name <* string ": ")
       content)

(* src_LANG[headers]{your code} *)
let inline_source_code =
  let language = take_while1 (fun c -> is_letter c || is_digit c) in
  let options =
    between_char '[' ']' (take_while1 (fun c -> non_eol c && c <> ']'))
  in
  let code =
    between_char '{' '}' (take_while1 (fun c -> non_eol c && c <> '}'))
  in
  string "src_"
  *> lift3
       (fun language options code ->
         Inline_Source_Block { language; options; code })
       language options code

let id = ref 0

let incr_id id =
  incr id;
  !id

let footnote_inline_definition config ?(break = false) definition =
  let choices =
    [ markdown_image config (* ; nested_link config
                             * ; link config *)
    ; nested_link_or_link config
    ; email
    ; link_inline
    ; radio_target
    ; target
    ; latex_fragment config
    ; nested_emphasis config
    ; entity
    ; code config
    ; subscript config
    ; superscript config
    ; plain config
    ; whitespaces
    ]
  in
  let choices =
    if break then
      List.cons hard_breakline choices
    else
      choices
  in
  let parser = many1 (choice choices) in
  match parse_string ~consume:All parser definition with
  | Ok result ->
    let result = concat_plains_without_pos result in
    result
  | Error _e -> [ Plain definition ]

let latex_footnote config =
  string "[fn::" *> take_while1 (fun c -> c <> ']' && non_eol c) <* char ']'
  >>| fun definition ->
  Footnote_Reference
    { id = incr_id id
    ; name = ""
    ; definition = Some (footnote_inline_definition config definition)
    }

let markdown_footnote_reference =
  Markdown_footnote.reference >>= fun name ->
  return (Footnote_Reference { id = incr_id id; name; definition = None })

let org_inline_footnote_or_reference config =
  latex_footnote config
  <|>
  let name_part =
    string "[fn:" *> take_while1 (fun c -> c <> ':' && c <> ']' && non_eol c)
    <* optional (char ':')
  in
  let definition_part =
    take_while (fun c -> c <> ']' && non_eol c) <* char ']'
  in
  lift2
    (fun name definition ->
      let name =
        if name = "" then (
          incr id;
          "_anon_" ^ string_of_int !id
        ) else
          name
      in
      if definition = "" then
        Footnote_Reference { id = incr_id id; name; definition = None }
      else
        Footnote_Reference
          { id = incr_id id
          ; name
          ; definition = Some (footnote_inline_definition config definition)
          })
    name_part definition_part

let inline_footnote_or_reference config =
  match config.format with
  | Conf.Org -> org_inline_footnote_or_reference config
  | Conf.Markdown -> markdown_footnote_reference

let break_or_line =
  let line = line >>= fun s -> return (Plain s) in
  choice [ line; hard_breakline; breakline ]

(* choice [line; breakline; allow_breakline] *)

(* TODO: Allow to disable this *)
let block_reference _config =
  block_ref >>| fun s ->
  let inner_s = String.sub s 2 (String.length s - 4) in
  Link
    { label = []
    ; url = Block_ref inner_s
    ; title = None
    ; full_text = s
    ; metadata = ""
    }

let hash_tag config =
  let hashtag_name_part =
    take_while1 (fun c -> non_space_eol c && c <> '[')
    >>| (fun s -> Plain s)
    (* <|> nested_link config <|> link config *)
    <|> nested_link_or_link config
    <|> (any_char_string >>| fun s -> Plain s)
  in
  char '#' *> pos >>= fun pos' ->
  Hash_tag.hashtag_name >>= fun tagname ->
  return
    (match
       parse_string ~consume:All
         (fix (fun m -> List.cons <$> hashtag_name_part <*> m <|> return []))
         tagname
     with
    | Ok l ->
      List.map
        (function
          | Nested_link link -> Nested_link (Nested_link.forward_pos link pos')
          | other -> other)
        (concat_plains_without_pos l)
    | Error _ -> [ Plain tagname ])
  >>| fun l -> Tag l

let hash_tag_value_string tag =
  match tag with
  | Tag l ->
    String.concat ""
    @@ List.map
         (function
           | Nested_link t -> t.content
           | Link link -> link.full_text
           | Plain s -> s
           | _ -> "")
         l
  | _ -> failwith "unreachable"

let inline_hiccup = Hiccup.parse >>| fun s -> Inline_Hiccup s
let inline_html = Raw_html.parse >>| fun s -> Inline_Html s

(* TODO: configurable, re-order *)
let inline_choices state config : t_with_pos Angstrom.t =
  let is_markdown = config.format = Conf.Markdown in
  let p =
    if is_markdown then
      peek_char_fail >>= function
      | '\n' -> breakline
      | '#' -> hash_tag config
      | '*'
      | '~' ->
        nested_emphasis config
      | '_' -> nested_emphasis ~state config <|> subscript config
      | '^' -> nested_emphasis config <|> superscript config
      | '=' -> nested_emphasis config
      | '$' -> latex_fragment config
      | '\\' -> latex_fragment config <|> entity
      | '[' ->
        inline_footnote_or_reference config
        <|> nested_link_or_link config
        (* <|> nested_link config <|> link config *) <|> timestamp
        <|> statistics_cookie <|> inline_hiccup
      | '<' -> quick_link <|> timestamp <|> inline_html <|> email
      | '{' -> macro config
      | '!' -> markdown_image config
      | '@' -> export_snippet
      | '`' -> code config
      | 'S'
      | 'C'
      | 'D'
      | 's'
      | 'c'
      | 'd' ->
        timestamp
      | '(' -> block_reference config
      | ' ' -> Markdown_line_breaks.parse >>| fun _ -> Hard_Break_Line
      | _ -> link_inline
    else
      peek_char_fail >>= function
      | '\n' -> breakline
      | '#' -> hash_tag config
      | '*'
      | '/'
      | '+' ->
        nested_emphasis ~state config
      | '_' -> nested_emphasis ~state config <|> subscript config
      | '^' -> nested_emphasis config <|> superscript config
      | '$' -> latex_fragment config
      | '\\' ->
        org_hard_breakline
        >>| (fun _ -> Hard_Break_Line)
        <|> latex_fragment config <|> entity
      | '[' ->
        nested_link_or_link config (* nested_link config <|> link config *)
        <|> timestamp
        <|> inline_footnote_or_reference config
        <|> statistics_cookie <|> inline_hiccup
      | '<' ->
        quick_link <|> target <|> radio_target <|> timestamp <|> inline_html
        <|> email
      | '{' -> macro config
      | '!' -> markdown_image config
      | '@' -> export_snippet
      | '=' -> code config <|> verbatim
      | '~' -> code config
      | 'S'
      | 'C'
      | 'D'
      | 's'
      | 'c'
      | 'd' ->
        timestamp
      | '(' -> block_reference config
      | _ -> link_inline
  in
  let p' = p <|> plain ~state config in
  if config.inline_type_with_pos then
    lift3
      (fun start_pos t end_pos -> (t, Some { start_pos; end_pos }))
      pos p' pos
  else
    (fun t -> (t, None)) <$> p'

let parse_angstrom config =
  let state = { last_plain_char = None } in
  many1 (inline_choices state config)
  >>| (fun l -> concat_plains l)
  <?> "inline"

(** Pure-OCaml MD fast path: plain + #tag + [[page]] + ((block)) + Break_Line.
    No Parseff/effects — faster than Angstrom on Logseq-style titles.
    Returns None when emphasis, markdown links, urls, nested refs, etc. appear. *)
let try_fast_md_inline s =
  let n = String.length s in
  if n = 0 then
    None
  else
    let rec gate i =
      if i >= n then
        true
      else
        match s.[i] with
        | '*'
        | '_'
        | '`'
        | '~'
        | '='
        | '$'
        | '\\'
        | '!'
        | '<'
        | '{'
        | '@'
        | '^' ->
          false
        | ':' when i + 1 < n && s.[i + 1] = '/' -> false
        | _ -> gate (i + 1)
    in
    if not (gate 0) then
      None
    else
      let is_ws = function
        | ' '
        | '\t' ->
          true
        | _ -> false
      in
      let is_tag_boundary = function
        | ' '
        | '\t'
        | '\n'
        | '\r' ->
          true
        | _ -> false
      in
      let tag_trail = function
        | ','
        | ';'
        | '.'
        | '!'
        | '?'
        | '\''
        | '"'
        | ':'
        | '#' ->
          true
        | _ -> false
      in
      let acc = ref [] in
      let i = ref 0 in
      let plain_start = ref 0 in
      let complex = ref false in
      let flush_plain stop =
        if stop > !plain_start then
          acc := Plain (String.sub s !plain_start (stop - !plain_start)) :: !acc
      in
      let page_ref_end i0 =
        if i0 + 1 >= n || s.[i0] <> '[' || s.[i0 + 1] <> '[' then
          None
        else
          let rec loop j depth =
            if j + 1 >= n then
              None
            else if s.[j] = '[' && s.[j + 1] = '[' then
              loop (j + 2) (depth + 1)
            else if s.[j] = ']' && s.[j + 1] = ']' then
              if depth = 1 then
                Some (j + 2)
              else
                loop (j + 2) (depth - 1)
            else
              loop (j + 1) depth
          in
          loop (i0 + 2) 1
      in
      let block_ref_end i0 =
        if i0 + 1 >= n || s.[i0] <> '(' || s.[i0 + 1] <> '(' then
          None
        else
          let rec loop j =
            if j + 1 >= n then
              None
            else if s.[j] = ')' && s.[j + 1] = ')' then
              Some (j + 2)
            else
              loop (j + 1)
          in
          loop (i0 + 2)
      in
      while !i < n && not !complex do
        match s.[!i] with
        | '\n'
        | '\r' ->
          (* Two trailing spaces before newline = CommonMark hard break. *)
          let rec count_spaces k =
            if k > !plain_start && s.[k - 1] = ' ' then
              count_spaces (k - 1)
            else
              k
          in
          let sp = count_spaces !i in
          if !i - sp >= 2 then (
            flush_plain sp;
            acc := Hard_Break_Line :: !acc
          ) else (
            flush_plain !i;
            acc := Break_Line :: !acc
          );
          if s.[!i] = '\r' then (
            incr i;
            if !i < n && s.[!i] = '\n' then incr i
          ) else
            incr i;
          plain_start := !i
        | '#'
          when !i + 1 < n
               && (not (is_ws s.[!i + 1]))
               && s.[!i + 1] <> '#'
               && (!i = 0 || is_tag_boundary s.[!i - 1] || tag_trail s.[!i - 1])
          ->
          flush_plain !i;
          let start = !i + 1 in
          let j = ref start in
          let has_bracket = ref false in
          while !j < n && (not (is_ws s.[!j])) && s.[!j] <> '\n' do
            if s.[!j] = '[' then has_bracket := true;
            incr j
          done;
          if !has_bracket then
            complex := true
          else
            let raw = String.sub s start (!j - start) in
            let rec name_len k =
              if k > 0 && tag_trail raw.[k - 1] then
                name_len (k - 1)
              else
                k
            in
            let nl = name_len (String.length raw) in
            if nl = 0 then
              complex := true
            else (
              acc := Tag [ Plain (String.sub raw 0 nl) ] :: !acc;
              if nl < String.length raw then
                acc :=
                  Plain (String.sub raw nl (String.length raw - nl)) :: !acc;
              i := !j;
              plain_start := !j
            )
        | '[' when !i + 1 < n && s.[!i + 1] = '[' -> (
          match page_ref_end !i with
          | Some e ->
            let name = String.sub s (!i + 2) (e - !i - 4) in
            if String.contains name '[' then
              complex := true
            else (
              flush_plain !i;
              acc :=
                Link
                  { url = Page_ref name
                  ; label = [ Plain "" ]
                  ; title = None
                  ; full_text = "[[" ^ name ^ "]]"
                  ; metadata = ""
                  }
                :: !acc;
              i := e;
              plain_start := e
            )
          | None -> complex := true)
        | '[' -> complex := true
        | '(' when !i + 1 < n && s.[!i + 1] = '(' -> (
          match block_ref_end !i with
          | Some e ->
            flush_plain !i;
            let id = String.sub s (!i + 2) (e - !i - 4) in
            acc :=
              Link
                { url = Block_ref id
                ; label = [ Plain "" ]
                ; title = None
                ; full_text = "((" ^ id ^ "))"
                ; metadata = ""
                }
              :: !acc;
            i := e;
            plain_start := e
          | None -> incr i)
        | _ -> incr i
      done;
      if !complex then
        None
      else (
        flush_plain n;
        match !acc with
        | [] -> None
        | _ ->
          Some (concat_plains (List.map (fun t -> (t, None)) (List.rev !acc)))
      )

(** String-level equivalent of [parse]: try the pure-OCaml Markdown fast
    path first and fall back to the Angstrom parser. Avoids copying [s]
    through Angstrom's take_while when the fast path applies. *)
let parse_opt config s =
  if Conf.is_markdown config && not config.inline_type_with_pos then
    match try_fast_md_inline s with
    | Some result -> Some result
    | None -> (
      match parse_string ~consume:All (parse_angstrom config) s with
      | Result.Ok result -> Some result
      | Result.Error _ -> None)
  else
    match parse_string ~consume:All (parse_angstrom config) s with
    | Result.Ok result -> Some result
    | Result.Error _ -> None

let parse config =
  if Conf.is_markdown config && not config.inline_type_with_pos then
    take_while (fun _ -> true) >>= fun s ->
    match try_fast_md_inline s with
    | Some result -> return result
    | None -> (
      match parse_string ~consume:All (parse_angstrom config) s with
      | Result.Ok result -> return result
      | Result.Error e -> fail e)
  else
    parse_angstrom config

let is_embed_data = function
  | Embed_data _ -> true
  | _ -> false

let string_of_url = function
  | File s
  | Search s
  | Page_ref s
  | Block_ref s
  | Embed_data s ->
    s
  | Complex { link; protocol = "file" } -> link
  | Complex { link; protocol } -> protocol ^ ":" ^ link

let rec ascii = function
  | Footnote_Reference ref -> Option.map_default asciis "" ref.definition
  | Link l -> asciis l.label
  | Emphasis (_, t) -> asciis t
  | Subscript l
  | Superscript l ->
    asciis l
  | Latex_Fragment (Inline s)
  | Plain s
  | Verbatim s ->
    s
  | Entity e -> e.Entity.unicode
  | _ -> ""

and asciis l = String.concat "" (List.map ascii l)
