type t = Ox.I8.t

let zero = Ox.I8.zero
let one = Ox.I8.one
let min_value = Ox.I8.min_value
let max_value = Ox.I8.max_value
let num_bits = Ox.I8.num_bits
let minus_one = Ox.I8.minus_one
let shift_left x y = (Ox.I8.shift_left [@inlined]) x y
let shift_right_arithmetic x y = (Ox.I8.shift_right_arithmetic [@inlined]) x y
let shift_right_logical x y = (Ox.I8.shift_right_logical [@inlined]) x y
let bit_and x y = (Ox.I8.bit_and [@inlined]) x y
let bit_or x y = (Ox.I8.bit_or [@inlined]) x y
let bit_xor x y = (Ox.I8.bit_xor [@inlined]) x y
let bswap x = (* No implementation for 8-bit integers *) x
let select x y z = (Ox.I8.select [@inlined]) x y z
let popcount x = (Ox.I8.popcount [@inlined]) x
let clz x = (Ox.I8.clz [@inlined]) x
let ctz x = (Ox.I8.ctz [@inlined]) x
let rem x y = (Ox.I8.rem [@inlined]) x y

module Wrapping = struct
  type nonrec t = t

  [%%template
  [@@@mode.default m = (global, local)]

  let equal x y = (Ox.I8.Wrapping.equal [@inlined]) x y
  let compare x y = (Ox.I8.Wrapping.compare [@inlined]) x y]

  let globalize x = (Ox.I8.Wrapping.globalize [@inlined]) x
  let shift_left x y = (Ox.I8.Wrapping.shift_left [@inlined]) x y
  let shift_right_arithmetic x y = (Ox.I8.Wrapping.shift_right_arithmetic [@inlined]) x y
  let shift_right_logical x y = (Ox.I8.Wrapping.shift_right_logical [@inlined]) x y
  let bit_and x y = (Ox.I8.Wrapping.bit_and [@inlined]) x y
  let bit_or x y = (Ox.I8.Wrapping.bit_or [@inlined]) x y
  let bit_xor x y = (Ox.I8.Wrapping.bit_xor [@inlined]) x y
  let bswap x = (* No implementation for 8-bit integers *) x
  let select x y z = (Ox.I8.Wrapping.select [@inlined]) x y z
  let popcount x = (Ox.I8.Wrapping.popcount [@inlined]) x
  let clz x = (Ox.I8.Wrapping.clz [@inlined]) x
  let ctz x = (Ox.I8.Wrapping.ctz [@inlined]) x
  let rem x y = (Ox.I8.Wrapping.rem [@inlined]) x y
  let add x y = (Ox.I8.Wrapping.add [@inlined]) x y
  let sub x y = (Ox.I8.Wrapping.sub [@inlined]) x y
  let neg x = (Ox.I8.Wrapping.neg [@inlined]) x
  let succ x = (Ox.I8.Wrapping.succ [@inlined]) x
  let pred x = (Ox.I8.Wrapping.pred [@inlined]) x
  let mul x y = (Ox.I8.Wrapping.mul [@inlined]) x y
  let div x y = (Ox.I8.Wrapping.div [@inlined]) x y
  let zero = Ox.I8.Wrapping.zero
  let one = Ox.I8.Wrapping.one
  let min_value = Ox.I8.Wrapping.min_value
  let max_value = Ox.I8.Wrapping.max_value
  let num_bits = Ox.I8.Wrapping.num_bits
  let minus_one = Ox.I8.Wrapping.minus_one

  module O = struct
    let ( = ) x y = (Ox.I8.Wrapping.O.( = ) [@inlined]) x y
    let ( <> ) x y = (Ox.I8.Wrapping.O.( <> ) [@inlined]) x y
    let ( >= ) x y = (Ox.I8.Wrapping.O.( >= ) [@inlined]) x y
    let ( > ) x y = (Ox.I8.Wrapping.O.( > ) [@inlined]) x y
    let ( <= ) x y = (Ox.I8.Wrapping.O.( <= ) [@inlined]) x y
    let ( < ) x y = (Ox.I8.Wrapping.O.( < ) [@inlined]) x y
    let ( lsl ) x y = (Ox.I8.Wrapping.O.( lsl ) [@inlined]) x y
    let ( lsr ) x y = (Ox.I8.Wrapping.O.( lsr ) [@inlined]) x y
    let ( asr ) x y = (Ox.I8.Wrapping.O.( asr ) [@inlined]) x y
    let ( land ) x y = (Ox.I8.Wrapping.O.( land ) [@inlined]) x y
    let ( lor ) x y = (Ox.I8.Wrapping.O.( lor ) [@inlined]) x y
    let ( lxor ) x y = (Ox.I8.Wrapping.O.( lxor ) [@inlined]) x y
    let ( + ) x y = (Ox.I8.Wrapping.O.( + ) [@inlined]) x y
    let ( - ) x y = (Ox.I8.Wrapping.O.( - ) [@inlined]) x y
    let ( * ) x y = (Ox.I8.Wrapping.O.( * ) [@inlined]) x y
    let ( / ) x y = (Ox.I8.Wrapping.O.( / ) [@inlined]) x y
    let rem x y = (Ox.I8.Wrapping.O.rem [@inlined]) x y
    let ( ~- ) x = (Ox.I8.Wrapping.O.( ~- ) [@inlined]) x
  end

  let unsafe_div x y = (Ox.I8.Wrapping.unsafe_div [@inlined]) x y
  let unsafe_rem x y = (Ox.I8.Wrapping.unsafe_rem [@inlined]) x y
end

module Checked = struct
  type nonrec t = t

  [%%template
  [@@@mode.default m = (global, local)]

  let equal x y = (Ox.I8.Checked.equal [@inlined]) x y
  let compare x y = (Ox.I8.Checked.compare [@inlined]) x y]

  let globalize x = (Ox.I8.Checked.globalize [@inlined]) x
  let shift_left x y = (Ox.I8.Checked.shift_left [@inlined]) x y
  let shift_right_arithmetic x y = (Ox.I8.Checked.shift_right_arithmetic [@inlined]) x y
  let shift_right_logical x y = (Ox.I8.Checked.shift_right_logical [@inlined]) x y
  let bit_and x y = (Ox.I8.Checked.bit_and [@inlined]) x y
  let bit_or x y = (Ox.I8.Checked.bit_or [@inlined]) x y
  let bit_xor x y = (Ox.I8.Checked.bit_xor [@inlined]) x y
  let bswap x = (* No implementation for 8-bit integers *) x
  let select x y z = (Ox.I8.Checked.select [@inlined]) x y z
  let popcount x = (Ox.I8.Checked.popcount [@inlined]) x
  let clz x = (Ox.I8.Checked.clz [@inlined]) x
  let ctz x = (Ox.I8.Checked.ctz [@inlined]) x
  let rem x y = (Ox.I8.Checked.rem [@inlined]) x y
  let add x y = (Ox.I8.Checked.add [@inlined]) x y
  let sub x y = (Ox.I8.Checked.sub [@inlined]) x y
  let neg x = (Ox.I8.Checked.neg [@inlined]) x
  let succ x = (Ox.I8.Checked.succ [@inlined]) x
  let pred x = (Ox.I8.Checked.pred [@inlined]) x
  let mul x y = (Ox.I8.Checked.mul [@inlined]) x y
  let div x y = (Ox.I8.Checked.div [@inlined]) x y
  let zero = Ox.I8.Checked.zero
  let one = Ox.I8.Checked.one
  let min_value = Ox.I8.Checked.min_value
  let max_value = Ox.I8.Checked.max_value
  let num_bits = Ox.I8.Checked.num_bits
  let minus_one = Ox.I8.Checked.minus_one

  module O = struct
    let ( = ) x y = (Ox.I8.Checked.O.( = ) [@inlined]) x y
    let ( <> ) x y = (Ox.I8.Checked.O.( <> ) [@inlined]) x y
    let ( >= ) x y = (Ox.I8.Checked.O.( >= ) [@inlined]) x y
    let ( > ) x y = (Ox.I8.Checked.O.( > ) [@inlined]) x y
    let ( <= ) x y = (Ox.I8.Checked.O.( <= ) [@inlined]) x y
    let ( < ) x y = (Ox.I8.Checked.O.( < ) [@inlined]) x y
    let ( lsl ) x y = (Ox.I8.Checked.O.( lsl ) [@inlined]) x y
    let ( lsr ) x y = (Ox.I8.Checked.O.( lsr ) [@inlined]) x y
    let ( asr ) x y = (Ox.I8.Checked.O.( asr ) [@inlined]) x y
    let ( land ) x y = (Ox.I8.Checked.O.( land ) [@inlined]) x y
    let ( lor ) x y = (Ox.I8.Checked.O.( lor ) [@inlined]) x y
    let ( lxor ) x y = (Ox.I8.Checked.O.( lxor ) [@inlined]) x y
    let ( + ) x y = (Ox.I8.Checked.O.( + ) [@inlined]) x y
    let ( - ) x y = (Ox.I8.Checked.O.( - ) [@inlined]) x y
    let ( * ) x y = (Ox.I8.Checked.O.( * ) [@inlined]) x y
    let ( / ) x y = (Ox.I8.Checked.O.( / ) [@inlined]) x y
    let rem x y = (Ox.I8.Checked.O.rem [@inlined]) x y
    let ( ~- ) x = (Ox.I8.Checked.O.( ~- ) [@inlined]) x
  end
end

[%%template
[@@@mode.default m = (global, local)]

let equal x y = (Ox.I8.equal [@inlined]) x y
let compare x y = (Ox.I8.compare [@inlined]) x y]

let globalize x = (Ox.I8.globalize [@inlined]) x
let t_of_sexp sexp = (Ox.I8.t_of_sexp [@inlined]) sexp

[%%template
[@@@alloc.default a @ l = (heap @ global, stack @ local)]

let sexp_of_t x = (Ox.I8.sexp_of_t [@alloc a] [@inlined]) x [@exclave_if_stack a]]

let quickcheck_generator = Ox.I8.quickcheck_generator
let quickcheck_observer = Ox.I8.quickcheck_observer
let quickcheck_shrinker = Ox.I8.quickcheck_shrinker
