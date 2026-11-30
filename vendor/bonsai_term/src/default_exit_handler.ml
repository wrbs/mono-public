open! Core

let ctrl_c_handler_wrapper ~on_ctrl_c ~base_handler (event : Event.t) =
  match event with
  | Key_press { key = ASCII ('C' | 'c'); mods = [ Ctrl ] } -> on_ctrl_c ()
  | Key_press { key = Uchar uchar; mods = [ Ctrl ] }
    when Uchar.equal (Uchar.of_char 'C') uchar || Uchar.equal (Uchar.of_char 'c') uchar ->
    on_ctrl_c ()
  | event -> base_handler event
;;
