module Lab4

// 1. Два способа передачи параметров
let boundsTuple (x, y) = min x y, max x y
let boundsCurried x y = min x y, max x y

// 2–3. Сумма элементов списка
let rec sum = function
    | [] -> 0
    | x :: xs -> x + sum xs

let sumTail values =
    let rec loop acc = function
        | [] -> acc
        | x :: xs -> loop (acc + x) xs
    loop 0 values

// 4. Автомат светофора. Каждый такт продвигает цикл на один шаг.
type Light = Red | Green | Yellow

let rec red = function
    | [] -> Red
    | () :: rest -> green rest
and green = function
    | [] -> Green
    | () :: rest -> yellow rest
and yellow = function
    | [] -> Yellow
    | () :: rest -> red rest

// 5–7. Функции как аргументы и вывод типов
let applyTuple (a:int, b:int, c:int, f) = f (a, b, c)
let applyCurried (a:int) (b:int) (c:int) f = f a b c
let triple a b c = a, b, c
let typedTriple a b c = a + 0, b + 0.0, c + ""

let combine3 op a b c = op (op a b) c
let addInts = combine3 (fun (x:int) y -> x + y)
let addFloats = combine3 (fun (x:float) y -> x + y)
let addStrings = combine3 (fun (x:string) y -> x + y)

// 8–9. Генерация кортежей и рекурсивный обход списка
let evenPowers =
    [ for n in 1..10 do
        if n % 2 = 0 then yield (n, n*n, n*n*n) ]

let rec squaresIf (xs:int list) =
    if xs.IsEmpty then []
    else xs.Head * xs.Head :: squaresIf xs.Tail

let rec squaresMatch = function
    | [] -> []
    | (x :: xs) -> x*x :: squaresMatch xs

// 10–12. Те же три комбинации в трёх формах записи
let odd x = x % 2 <> 0
let square x = x*x
let indexPairs xs = List.zip [1..List.length xs] xs

let nested xs =
    let ys = List.sort (List.map square (List.filter odd xs))
    List.sum ys, List.fold (+) 0 ys, indexPairs ys

let piped xs =
    let ys = xs |> List.filter odd |> List.map square |> List.sort
    (ys |> List.sum), (ys |> List.fold (+) 0), (ys |> indexPairs)

let composed xs =
    let prepare = List.filter odd >> List.map square >> List.sort
    let total = prepare >> List.sum
    let folded = prepare >> List.fold (+) 0
    let paired = prepare >> indexPairs
    total xs, folded xs, paired xs

[<EntryPoint>]
let main _ =
    let xs = [3; -1; 2; 5]
    printfn "1. %A / %A" (boundsTuple (7, 2)) (boundsCurried 7 2)
    printfn "2–3. %d / %d" (sum xs) (sumTail xs)
    let states = [for n in 0..3 -> red (List.replicate n ())]
    printfn "4. %A" states
    let t = applyTuple (2, 3, 4, fun (a,b,c) -> a+b+c)
    let u = applyCurried 2 3 4 (fun a b c -> a+b+c)
    printfn "5. %d / %d" t u
    printfn "6. %A / %A" (triple true 'X' 8) (typedTriple 2 1.5 "F#")
    printfn "7. %d / %.1f / %s" (addInts 1 2 3)
        (addFloats 0.5 1.0 2.0) (addStrings "F" "S" "!")
    printfn "8. %A" evenPowers
    printfn "9. %A / %A" (squaresIf xs) (squaresMatch xs)
    for name, fn in ["10", nested; "11", piped; "12", composed] do
        printfn "%s. %A" name (fn xs)
    0
