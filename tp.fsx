let rec iter v f n =
    match n with
    | 0 -> v
    | _ -> f n (iter v f (n - 1))

let power x n = iter 1 (fun n r-> r*x) n
let range n = iter [] (fun n0 r->(n-n0)::r) n 

// printfn "%i" (iter 0 (+) 10)
// printfn "%i" (iter 1 (*) 10)
// printfn "%i" (power 2 8)
// printfn "%A" (range 10)

let rec somme l = 
 match l with 
 []     ->
 x::xs  -> x + somme xs 
git init
 printfn "%i" (somme (range 11))