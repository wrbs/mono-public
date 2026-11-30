type t = Ox.U16.t

let zero = Ox.U16.zero
let one = Ox.U16.one
let min_value = Ox.U16.min_value
let max_value = Ox.U16.max_value
let num_bits = Ox.U16.num_bits
let shift_left x y = (Ox.U16.shift_left [@inlined]) x y
let shift_right x y = (Ox.U16.shift_right [@inlined]) x y
let bit_and x y = (Ox.U16.bit_and [@inlined]) x y
let bit_or x y = (Ox.U16.bit_or [@inlined]) x y
let bit_xor x y = (Ox.U16.bit_xor [@inlined]) x y
let bswap x = (Ox.U16.bswap [@inlined]) x
let select x y z = (Ox.U16.select [@inlined]) x y z
let popcount x = (Ox.U16.popcount [@inlined]) x
let clz x = (Ox.U16.clz [@inlined]) x
let ctz x = (Ox.U16.ctz [@inlined]) x
let div x y = (Ox.U16.div [@inlined]) x y
let rem x y = (Ox.U16.rem [@inlined]) x y

module Wrapping = struct
  type nonrec t = t

  [%%template
  [@@@mode.default m = (global, local)]

  let equal x y = (Ox.U16.Wrapping.equal [@inlined]) x y
  let compare x y = (Ox.U16.Wrapping.compare [@inlined]) x y]

  let globalize x = (Ox.U16.Wrapping.globalize [@inlined]) x
  let shift_left x y = (Ox.U16.Wrapping.shift_left [@inlined]) x y
  let shift_right x y = (Ox.U16.Wrapping.shift_right [@inlined]) x y
  let bit_and x y = (Ox.U16.Wrapping.bit_and [@inlined]) x y
  let bit_or x y = (Ox.U16.Wrapping.bit_or [@inlined]) x y
  let bit_xor x y = (Ox.U16.Wrapping.bit_xor [@inlined]) x y
  let bswap x = (Ox.U16.Wrapping.bswap [@inlined]) x
  let select x y z = (Ox.U16.Wrapping.select [@inlined]) x y z
  let popcount x = (Ox.U16.Wrapping.popcount [@inlined]) x
  let clz x = (Ox.U16.Wrapping.clz [@inlined]) x
  let ctz x = (Ox.U16.Wrapping.ctz [@inlined]) x
  let rem x y = (Ox.U16.Wrapping.rem [@inlined]) x y
  let add x y = (Ox.U16.Wrapping.add [@inlined]) x y
  let sub x y = (Ox.U16.Wrapping.sub [@inlined]) x y
  let succ x = (Ox.U16.Wrapping.succ [@inlined]) x
  let pred x = (Ox.U16.Wrapping.pred [@inlined]) x
  let mul x y = (Ox.U16.Wrapping.mul [@inlined]) x y
  let div x y = (Ox.U16.Wrapping.div [@inlined]) x y
  let zero = Ox.U16.Wrapping.zero
  let one = Ox.U16.Wrapping.one
  let min_value = Ox.U16.Wrapping.min_value
  let max_value = Ox.U16.Wrapping.max_value
  let num_bits = Ox.U16.Wrapping.num_bits

  module O = struct
    let ( = ) x y = (Ox.U16.Wrapping.O.( = ) [@inlined]) x y
    let ( <> ) x y = (Ox.U16.Wrapping.O.( <> ) [@inlined]) x y
    let ( >= ) x y = (Ox.U16.Wrapping.O.( >= ) [@inlined]) x y
    let ( > ) x y = (Ox.U16.Wrapping.O.( > ) [@inlined]) x y
    let ( <= ) x y = (Ox.U16.Wrapping.O.( <= ) [@inlined]) x y
    let ( < ) x y = (Ox.U16.Wrapping.O.( < ) [@inlined]) x y
    let ( lsl ) x y = (Ox.U16.Wrapping.O.( lsl ) [@inlined]) x y
    let ( lsr ) x y = (Ox.U16.Wrapping.O.( lsr ) [@inlined]) x y
    let ( land ) x y = (Ox.U16.Wrapping.O.( land ) [@inlined]) x y
    let ( lor ) x y = (Ox.U16.Wrapping.O.( lor ) [@inlined]) x y
    let ( lxor ) x y = (Ox.U16.Wrapping.O.( lxor ) [@inlined]) x y
    let ( + ) x y = (Ox.U16.Wrapping.O.( + ) [@inlined]) x y
    let ( - ) x y = (Ox.U16.Wrapping.O.( - ) [@inlined]) x y
    let ( * ) x y = (Ox.U16.Wrapping.O.( * ) [@inlined]) x y
    let ( / ) x y = (Ox.U16.Wrapping.O.( / ) [@inlined]) x y
    let rem x y = (Ox.U16.Wrapping.O.rem [@inlined]) x y
  end

  let unsafe_div x y = (Ox.U16.Wrapping.unsafe_div [@inlined]) x y
  let unsafe_rem x y = (Ox.U16.Wrapping.unsafe_rem [@inlined]) x y
end

module Checked = struct
  type nonrec t = t

  [%%template
  [@@@mode.default m = (global, local)]

  let equal x y = (Ox.U16.Checked.equal [@inlined]) x y
  let compare x y = (Ox.U16.Checked.compare [@inlined]) x y]

  let globalize x = (Ox.U16.Checked.globalize [@inlined]) x
  let shift_left x y = (Ox.U16.Checked.shift_left [@inlined]) x y
  let shift_right x y = (Ox.U16.Checked.shift_right [@inlined]) x y
  let bit_and x y = (Ox.U16.Checked.bit_and [@inlined]) x y
  let bit_or x y = (Ox.U16.Checked.bit_or [@inlined]) x y
  let bit_xor x y = (Ox.U16.Checked.bit_xor [@inlined]) x y
  let bswap x = (Ox.U16.Checked.bswap [@inlined]) x
  let select x y z = (Ox.U16.Checked.select [@inlined]) x y z
  let popcount x = (Ox.U16.Checked.popcount [@inlined]) x
  let clz x = (Ox.U16.Checked.clz [@inlined]) x
  let ctz x = (Ox.U16.Checked.ctz [@inlined]) x
  let rem x y = (Ox.U16.Checked.rem [@inlined]) x y
  let add x y = (Ox.U16.Checked.add [@inlined]) x y
  let sub x y = (Ox.U16.Checked.sub [@inlined]) x y
  let succ x = (Ox.U16.Checked.succ [@inlined]) x
  let pred x = (Ox.U16.Checked.pred [@inlined]) x
  let mul x y = (Ox.U16.Checked.mul [@inlined]) x y
  let div x y = (Ox.U16.Checked.div [@inlined]) x y
  let zero = Ox.U16.Checked.zero
  let one = Ox.U16.Checked.one
  let min_value = Ox.U16.Checked.min_value
  let max_value = Ox.U16.Checked.max_value
  let num_bits = Ox.U16.Checked.num_bits

  module O = struct
    let ( = ) x y = (Ox.U16.Checked.O.( = ) [@inlined]) x y
    let ( <> ) x y = (Ox.U16.Checked.O.( <> ) [@inlined]) x y
    let ( >= ) x y = (Ox.U16.Checked.O.( >= ) [@inlined]) x y
    let ( > ) x y = (Ox.U16.Checked.O.( > ) [@inlined]) x y
    let ( <= ) x y = (Ox.U16.Checked.O.( <= ) [@inlined]) x y
    let ( < ) x y = (Ox.U16.Checked.O.( < ) [@inlined]) x y
    let ( lsl ) x y = (Ox.U16.Checked.O.( lsl ) [@inlined]) x y
    let ( lsr ) x y = (Ox.U16.Checked.O.( lsr ) [@inlined]) x y
    let ( land ) x y = (Ox.U16.Checked.O.( land ) [@inlined]) x y
    let ( lor ) x y = (Ox.U16.Checked.O.( lor ) [@inlined]) x y
    let ( lxor ) x y = (Ox.U16.Checked.O.( lxor ) [@inlined]) x y
    let ( + ) x y = (Ox.U16.Checked.O.( + ) [@inlined]) x y
    let ( - ) x y = (Ox.U16.Checked.O.( - ) [@inlined]) x y
    let ( * ) x y = (Ox.U16.Checked.O.( * ) [@inlined]) x y
    let ( / ) x y = (Ox.U16.Checked.O.( / ) [@inlined]) x y
    let rem x y = (Ox.U16.Checked.O.rem [@inlined]) x y
  end
end

[%%template
[@@@mode.default m = (global, local)]

let equal x y = (Ox.U16.equal [@inlined]) x y
let compare x y = (Ox.U16.compare [@inlined]) x y]

let globalize x = (Ox.U16.globalize [@inlined]) x
let t_of_sexp sexp = (Ox.U16.t_of_sexp [@inlined]) sexp

[%%template
[@@@alloc.default a @ l = (heap @ global, stack @ local)]

let sexp_of_t x = (Ox.U16.sexp_of_t [@alloc a] [@inlined]) x [@exclave_if_stack a]]

let quickcheck_generator = Ox.U16.quickcheck_generator
let quickcheck_observer = Ox.U16.quickcheck_observer
let quickcheck_shrinker = Ox.U16.quickcheck_shrinker
