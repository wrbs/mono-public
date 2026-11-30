type t = Ox.U8.t

let zero = Ox.U8.zero
let one = Ox.U8.one
let min_value = Ox.U8.min_value
let max_value = Ox.U8.max_value
let num_bits = Ox.U8.num_bits
let shift_left x y = (Ox.U8.shift_left [@inlined]) x y
let shift_right x y = (Ox.U8.shift_right [@inlined]) x y
let bit_and x y = (Ox.U8.bit_and [@inlined]) x y
let bit_or x y = (Ox.U8.bit_or [@inlined]) x y
let bit_xor x y = (Ox.U8.bit_xor [@inlined]) x y
let bswap x = (* No implementation for 8-bit integers *) x
let select x y z = (Ox.U8.select [@inlined]) x y z
let popcount x = (Ox.U8.popcount [@inlined]) x
let clz x = (Ox.U8.clz [@inlined]) x
let ctz x = (Ox.U8.ctz [@inlined]) x
let div x y = (Ox.U8.div [@inlined]) x y
let rem x y = (Ox.U8.rem [@inlined]) x y

module Wrapping = struct
  type nonrec t = t

  [%%template
  [@@@mode.default m = (global, local)]

  let equal x y = (Ox.U8.Wrapping.equal [@inlined]) x y
  let compare x y = (Ox.U8.Wrapping.compare [@inlined]) x y]

  let globalize x = (Ox.U8.Wrapping.globalize [@inlined]) x
  let shift_left x y = (Ox.U8.Wrapping.shift_left [@inlined]) x y
  let shift_right x y = (Ox.U8.Wrapping.shift_right [@inlined]) x y
  let bit_and x y = (Ox.U8.Wrapping.bit_and [@inlined]) x y
  let bit_or x y = (Ox.U8.Wrapping.bit_or [@inlined]) x y
  let bit_xor x y = (Ox.U8.Wrapping.bit_xor [@inlined]) x y
  let bswap x = (* No implementation for 8-bit integers *) x
  let select x y z = (Ox.U8.Wrapping.select [@inlined]) x y z
  let popcount x = (Ox.U8.Wrapping.popcount [@inlined]) x
  let clz x = (Ox.U8.Wrapping.clz [@inlined]) x
  let ctz x = (Ox.U8.Wrapping.ctz [@inlined]) x
  let rem x y = (Ox.U8.Wrapping.rem [@inlined]) x y
  let add x y = (Ox.U8.Wrapping.add [@inlined]) x y
  let sub x y = (Ox.U8.Wrapping.sub [@inlined]) x y
  let succ x = (Ox.U8.Wrapping.succ [@inlined]) x
  let pred x = (Ox.U8.Wrapping.pred [@inlined]) x
  let mul x y = (Ox.U8.Wrapping.mul [@inlined]) x y
  let div x y = (Ox.U8.Wrapping.div [@inlined]) x y
  let zero = Ox.U8.Wrapping.zero
  let one = Ox.U8.Wrapping.one
  let min_value = Ox.U8.Wrapping.min_value
  let max_value = Ox.U8.Wrapping.max_value
  let num_bits = Ox.U8.Wrapping.num_bits

  module O = struct
    let ( = ) x y = (Ox.U8.Wrapping.O.( = ) [@inlined]) x y
    let ( <> ) x y = (Ox.U8.Wrapping.O.( <> ) [@inlined]) x y
    let ( >= ) x y = (Ox.U8.Wrapping.O.( >= ) [@inlined]) x y
    let ( > ) x y = (Ox.U8.Wrapping.O.( > ) [@inlined]) x y
    let ( <= ) x y = (Ox.U8.Wrapping.O.( <= ) [@inlined]) x y
    let ( < ) x y = (Ox.U8.Wrapping.O.( < ) [@inlined]) x y
    let ( lsl ) x y = (Ox.U8.Wrapping.O.( lsl ) [@inlined]) x y
    let ( lsr ) x y = (Ox.U8.Wrapping.O.( lsr ) [@inlined]) x y
    let ( land ) x y = (Ox.U8.Wrapping.O.( land ) [@inlined]) x y
    let ( lor ) x y = (Ox.U8.Wrapping.O.( lor ) [@inlined]) x y
    let ( lxor ) x y = (Ox.U8.Wrapping.O.( lxor ) [@inlined]) x y
    let ( + ) x y = (Ox.U8.Wrapping.O.( + ) [@inlined]) x y
    let ( - ) x y = (Ox.U8.Wrapping.O.( - ) [@inlined]) x y
    let ( * ) x y = (Ox.U8.Wrapping.O.( * ) [@inlined]) x y
    let ( / ) x y = (Ox.U8.Wrapping.O.( / ) [@inlined]) x y
    let rem x y = (Ox.U8.Wrapping.O.rem [@inlined]) x y
  end

  let unsafe_div x y = (Ox.U8.Wrapping.unsafe_div [@inlined]) x y
  let unsafe_rem x y = (Ox.U8.Wrapping.unsafe_rem [@inlined]) x y
end

module Checked = struct
  type nonrec t = t

  [%%template
  [@@@mode.default m = (global, local)]

  let equal x y = (Ox.U8.Checked.equal [@inlined]) x y
  let compare x y = (Ox.U8.Checked.compare [@inlined]) x y]

  let globalize x = (Ox.U8.Checked.globalize [@inlined]) x
  let shift_left x y = (Ox.U8.Checked.shift_left [@inlined]) x y
  let shift_right x y = (Ox.U8.Checked.shift_right [@inlined]) x y
  let bit_and x y = (Ox.U8.Checked.bit_and [@inlined]) x y
  let bit_or x y = (Ox.U8.Checked.bit_or [@inlined]) x y
  let bit_xor x y = (Ox.U8.Checked.bit_xor [@inlined]) x y
  let bswap x = (* No implementation for 8-bit integers *) x
  let select x y z = (Ox.U8.Checked.select [@inlined]) x y z
  let popcount x = (Ox.U8.Checked.popcount [@inlined]) x
  let clz x = (Ox.U8.Checked.clz [@inlined]) x
  let ctz x = (Ox.U8.Checked.ctz [@inlined]) x
  let rem x y = (Ox.U8.Checked.rem [@inlined]) x y
  let add x y = (Ox.U8.Checked.add [@inlined]) x y
  let sub x y = (Ox.U8.Checked.sub [@inlined]) x y
  let succ x = (Ox.U8.Checked.succ [@inlined]) x
  let pred x = (Ox.U8.Checked.pred [@inlined]) x
  let mul x y = (Ox.U8.Checked.mul [@inlined]) x y
  let div x y = (Ox.U8.Checked.div [@inlined]) x y
  let zero = Ox.U8.Checked.zero
  let one = Ox.U8.Checked.one
  let min_value = Ox.U8.Checked.min_value
  let max_value = Ox.U8.Checked.max_value
  let num_bits = Ox.U8.Checked.num_bits

  module O = struct
    let ( = ) x y = (Ox.U8.Checked.O.( = ) [@inlined]) x y
    let ( <> ) x y = (Ox.U8.Checked.O.( <> ) [@inlined]) x y
    let ( >= ) x y = (Ox.U8.Checked.O.( >= ) [@inlined]) x y
    let ( > ) x y = (Ox.U8.Checked.O.( > ) [@inlined]) x y
    let ( <= ) x y = (Ox.U8.Checked.O.( <= ) [@inlined]) x y
    let ( < ) x y = (Ox.U8.Checked.O.( < ) [@inlined]) x y
    let ( lsl ) x y = (Ox.U8.Checked.O.( lsl ) [@inlined]) x y
    let ( lsr ) x y = (Ox.U8.Checked.O.( lsr ) [@inlined]) x y
    let ( land ) x y = (Ox.U8.Checked.O.( land ) [@inlined]) x y
    let ( lor ) x y = (Ox.U8.Checked.O.( lor ) [@inlined]) x y
    let ( lxor ) x y = (Ox.U8.Checked.O.( lxor ) [@inlined]) x y
    let ( + ) x y = (Ox.U8.Checked.O.( + ) [@inlined]) x y
    let ( - ) x y = (Ox.U8.Checked.O.( - ) [@inlined]) x y
    let ( * ) x y = (Ox.U8.Checked.O.( * ) [@inlined]) x y
    let ( / ) x y = (Ox.U8.Checked.O.( / ) [@inlined]) x y
    let rem x y = (Ox.U8.Checked.O.rem [@inlined]) x y
  end
end

[%%template
[@@@mode.default m = (global, local)]

let equal x y = (Ox.U8.equal [@inlined]) x y
let compare x y = (Ox.U8.compare [@inlined]) x y]

let globalize x = (Ox.U8.globalize [@inlined]) x
let t_of_sexp sexp = (Ox.U8.t_of_sexp [@inlined]) sexp

[%%template
[@@@alloc.default a @ l = (heap @ global, stack @ local)]

let sexp_of_t x = (Ox.U8.sexp_of_t [@alloc a] [@inlined]) x [@exclave_if_stack a]]

let quickcheck_generator = Ox.U8.quickcheck_generator
let quickcheck_observer = Ox.U8.quickcheck_observer
let quickcheck_shrinker = Ox.U8.quickcheck_shrinker
