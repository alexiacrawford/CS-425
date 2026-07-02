fun f x = x + x + 0;

fun length [] = 0
    length (head :: tail) = 1 + length tail ;

datatype mix = I of int | R of real ;

[I 8, R 4.3]

datatype list_i = empty_i | cons_i of int*list_i ;
datatype list_b = empty_b | cons_b of int*list_b ;