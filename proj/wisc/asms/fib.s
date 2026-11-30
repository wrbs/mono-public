alias %i,  %d

  mov %a, 1
  mov %b, 1
  mov %i, 20
.1
  bez %i, 2f
  mov %c, %a
  add %a, %a, %b
  mov %b, %c
  sub %i, %i, 1
  j 1b

.2
  j 2b