let rec iter v f n =
    match n with
    | 0 -> v
    | _ -> iter (f v n) f (n - 1)

let power x n = iter 1 (fun acc _ -> acc * x) n
let range n = iter [] (fun acc n0 -> (n - n0) :: acc) n |> List.rev
let powers x n =
    let _, acc =
        iter (0, []) (fun (exp, acc) _ -> (exp + 1, power x exp :: acc)) (n + 1)
    List.rev acc

printfn "%i" (iter 0 (+) 10)
printfn "%i" (iter 1 (*) 10)
printfn "%i" (power 2 8)
printfn "%A" (range 10)
printfn "%A" (powers 2 8)

let rec reduce v f l = 
    match l with 
    | []     -> v
    | x::xs  -> f x (reduce v f xs)


let mini x y = if x<y then x else y 
let maxi x y = if x<y then y else x 

printfn "%i" (reduce 0 (+) [14;12;18])
printfn "%i" (reduce 0 maxi [14;12;18])
printfn "%i" (reduce 0 mini [14;12;18])

let cat l1 l2 = reduce l2 (fun x xs->x::xs) l1
let rec map f l = 
    match l with 
    | [] -> []
    | x::xs -> (f x)::(map f xs) 

printfn "%A" (cat [1;2] [3;4])
printfn "%A" (map ((*) 2) [12; 8; 10])

let rec zipWith f l1 l2 =
    match l1, l2 with 
    | x::xs, y::ys -> f x y :: zipWith f xs ys
    | _ -> []

let somme l1 l2 = zipWith (+) l1 l2
let produit l1 l2 = zipWith (*) l1 l2
let dot l1 l2 = zipWith (*) l1 l2 |> List.fold (fun acc x -> acc + x) 0

printfn "%A" (somme [12;8;10] [1;4;-3])
printfn "%A" (produit [12;8;10] [1;4;-3])
printfn "%i" (dot [1;2] [3;4])


let rec filter f l =
    match l with 
    | [] -> []
    | x::xs -> if (f x) then x::(filter f xs) else filter f xs 

printfn "%A" (filter ((<) 10) [12;7;15;6])



let elem x xs = not ((filter ((=) x) xs) = [])
printfn "%A" (elem 3 [1;2;3;4])



let concat lls = reduce [] (fun xs acc -> acc @ xs) lls
printfn "%A" (concat [[1;2]; [3]; []; [4;5]])

let mem x l = reduce false (fun y acc -> acc || y = x) l

let union l1 l2 =
    reduce [] (fun x acc -> if mem x acc then acc else x :: acc) (l1 @ l2)
    |> List.rev

let inter l1 l2 =
    reduce [] (fun x acc -> if mem x l2 && not (mem x acc) then x :: acc else acc) l1
    |> List.rev

let diff l1 l2 =
    reduce [] (fun x acc -> if mem x l2 then acc else x :: acc) l1
    |> List.rev

printfn "%A" (union [1;2;3] [3;4;5])
printfn "%A" (inter [1;2;3] [3;4;5])
// printfn "%A" (diff [1;2;3] [3;4;5])

let inter s1 s2 = filter (fun x->elem x s2) s1
let diff s1 s2 = filter (fun x->not (elem x s2)) s1
let union s1 s2 = cat (diff s1 s2) s2

// printfn "%A" (inter [1;2;3] [3;4;5])
// printfn "%A" (diff [1;2;3] [3;4;5])
// printfn "%A" (union [1;2;3] [3;4;5])


printfn "%A" (map (fun x->if (elem x [1;2;3]) then "X" else " ") (map ((+) 1) (range 9)))

type Exp =
    | Val of int
    | Add of Exp * Exp
    | Mul of Exp * Exp

let exemple = Add (Val 1, Mul (Val 2, Val 3))

printfn "%A" exemple

let rec eval exp =
    match exp with
    | Val v -> v
    | Add (l, r) -> eval l + eval r
    | Mul (l, r) -> eval l * eval r

printfn "%i" (eval exemple)
