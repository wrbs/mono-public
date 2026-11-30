open! Base
open Iarray.O

(* Random permutation of the integers from 0 to 255 *)
let table =
  [: 78
   ; 204
   ; 117
   ; 2
   ; 223
   ; 76
   ; 21
   ; 190
   ; 23
   ; 161
   ; 182
   ; 112
   ; 159
   ; 136
   ; 118
   ; 192
   ; 129
   ; 35
   ; 229
   ; 5
   ; 211
   ; 108
   ; 4
   ; 130
   ; 7
   ; 167
   ; 254
   ; 124
   ; 57
   ; 245
   ; 249
   ; 67
   ; 95
   ; 74
   ; 243
   ; 41
   ; 56
   ; 53
   ; 107
   ; 70
   ; 163
   ; 44
   ; 250
   ; 180
   ; 106
   ; 194
   ; 96
   ; 220
   ; 196
   ; 156
   ; 40
   ; 97
   ; 60
   ; 218
   ; 144
   ; 152
   ; 122
   ; 178
   ; 29
   ; 185
   ; 225
   ; 158
   ; 79
   ; 54
   ; 105
   ; 147
   ; 135
   ; 162
   ; 18
   ; 172
   ; 43
   ; 103
   ; 197
   ; 234
   ; 87
   ; 139
   ; 58
   ; 227
   ; 248
   ; 89
   ; 168
   ; 102
   ; 141
   ; 73
   ; 6
   ; 69
   ; 193
   ; 154
   ; 179
   ; 28
   ; 8
   ; 42
   ; 110
   ; 233
   ; 252
   ; 82
   ; 241
   ; 20
   ; 174
   ; 19
   ; 188
   ; 27
   ; 34
   ; 184
   ; 123
   ; 213
   ; 157
   ; 61
   ; 242
   ; 36
   ; 219
   ; 153
   ; 251
   ; 26
   ; 49
   ; 212
   ; 177
   ; 155
   ; 1
   ; 85
   ; 92
   ; 16
   ; 39
   ; 63
   ; 131
   ; 181
   ; 50
   ; 125
   ; 121
   ; 31
   ; 137
   ; 109
   ; 133
   ; 81
   ; 253
   ; 148
   ; 210
   ; 208
   ; 164
   ; 228
   ; 232
   ; 37
   ; 93
   ; 150
   ; 149
   ; 209
   ; 127
   ; 224
   ; 191
   ; 52
   ; 24
   ; 165
   ; 143
   ; 199
   ; 119
   ; 140
   ; 132
   ; 236
   ; 46
   ; 186
   ; 17
   ; 100
   ; 13
   ; 66
   ; 170
   ; 94
   ; 22
   ; 240
   ; 231
   ; 183
   ; 10
   ; 173
   ; 72
   ; 187
   ; 214
   ; 169
   ; 48
   ; 9
   ; 98
   ; 114
   ; 128
   ; 55
   ; 202
   ; 217
   ; 238
   ; 115
   ; 201
   ; 111
   ; 12
   ; 83
   ; 195
   ; 68
   ; 145
   ; 120
   ; 75
   ; 88
   ; 62
   ; 205
   ; 33
   ; 239
   ; 0
   ; 226
   ; 215
   ; 189
   ; 198
   ; 175
   ; 101
   ; 171
   ; 222
   ; 64
   ; 134
   ; 113
   ; 65
   ; 91
   ; 59
   ; 71
   ; 138
   ; 206
   ; 80
   ; 230
   ; 25
   ; 221
   ; 99
   ; 11
   ; 90
   ; 151
   ; 47
   ; 14
   ; 200
   ; 3
   ; 116
   ; 216
   ; 247
   ; 51
   ; 15
   ; 246
   ; 255
   ; 176
   ; 84
   ; 104
   ; 244
   ; 142
   ; 77
   ; 86
   ; 166
   ; 237
   ; 45
   ; 30
   ; 235
   ; 32
   ; 38
   ; 203
   ; 146
   ; 160
   ; 207
   ; 126
  :]
;;

(* Use Int63 arithmetic here so that we get the same hashes under JSOO and Unix. *)
open Int63.O

let int63 = Int63.of_int
let char_to_int63 c = int63 (Char.to_int c)
let table n = int63 table.:(Int63.to_int_exn (n % int63 256))

let hash s =
  let len = String.length s in
  if Int.O.(len = 0)
  then 0
  else (
    let h = ref zero in
    let hh = Array.create zero ~len:4 in
    for j = 0 to 3 do
      h := table (char_to_int63 s.[0] + int63 j);
      for i = 1 to Int.O.(len - 1) do
        h := table (Int63.bit_xor !h (char_to_int63 s.[i]))
      done;
      hh.(j) <- !h
    done;
    let thirty_two_bit_hash =
      let rec loop i acc =
        if Int.O.(i >= 4)
        then acc
        else loop Int.O.(i + 1) (Int63.bit_or acc (Int63.shift_left hh.(i) Int.O.(8 * i)))
      in
      loop 0 zero
    in
    (* Ensure that the hash can fit in a positive 31-bit integer. This ensures both that
       it'll take 5 bytes (and not 9) in the bin-prot encoding, and that the ppx can
       include it as an integer literal in the transformed source files. *)
    Int63.to_int_exn (thirty_two_bit_hash % int63 Int.max_value_30_bits))
;;
