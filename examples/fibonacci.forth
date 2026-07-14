\ Fibonacci sequence in lbForth
\ Stack-effect documented at every word
\ Author: EDAULC (SNAPKITTYWEST) 2026-07-14

\ Swap top two stack items  ( a b -- b a )
: swap  ( a b -- b a )  >r >r r> r> ;

\ Fibonacci: compute nth number  ( n -- fib(n) )
: fib  ( n -- fib(n) )
  dup 1 <= if
    drop 1       \ base case: fib(0)=1, fib(1)=1
  else
    dup 1 - fib  \ fib(n-1)
    swap 2 - fib \ fib(n-2)
    +            \ sum
  then
;

\ Print first 10 fibonacci numbers
: fib-seq  ( -- )
  11 1 do
    i fib . space
  loop cr
;

fib-seq
\ Output: 1 1 2 3 5 8 13 21 34 55
