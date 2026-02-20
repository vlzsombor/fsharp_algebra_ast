module SimpleAst.Ast2

open System
open System.Linq
open System.Text.RegularExpressions
open SimpleAst
open SimpleAst.Ast

type Operator =
    | Addition
    | Subtract
    | Multiply
    | Divide

    member this.AsString =
        match this with
        | Addition -> "+"
        | Subtract -> "-"
        | Multiply -> "*"
        | Divide -> "/"

    member this.Calculate (n1: int) (n2: int) =
        match this with
        | Addition -> n1 + n2
        | Subtract -> n1 - n2
        | Multiply -> n1 * n2
        | Divide -> n1 / n2

    member this.Priority =
        match this with
        | Addition -> 1
        | Subtract -> 1
        | Multiply -> 2
        | Divide -> 2

type Precedent =
    | OpeningParenthesis
    | ClosingParenthesis

    member this.AsString =
        match this with
        | OpeningParenthesis -> "("
        | ClosingParenthesis -> ")"

type AstNode =
    | Operator of Operator
    | Number of int


let tryParseInt (s: string) =
    match System.Int32.TryParse s with
    | true, v -> Some v
    | false, _ -> None

let strToOperator (s: string) =
    match s with
    | "+" -> Operator Operator.Addition
    | "-" -> Operator Subtract
    | "*" -> Operator Multiply
    | "/" -> Operator Divide
    | s -> Number(Int32.Parse s)

let getTokens (input: string) =
    let cleanInput = input.Replace(" ", String.Empty)
    let pattern = @"[0-9]+|[\+\-\*\/\(\)]"

    Regex.Matches(cleanInput, pattern)
    |> Seq.cast<Match>
    |> Seq.map (fun m -> m.Value)

type Token =
    | Scalar of AstNode
    | Group of Token list
//LLM:
let groupTokens (tokens: string list) =
    let rec parse current (remaining: string list) =
        match remaining with
        | [] -> List.rev current, []
        | ")" :: tail -> List.rev current, tail
        | "(" :: tail ->
            let inner, next = parse [] tail
            parse (Group inner :: current) next
        | token :: tail -> parse (Scalar(strToOperator token) :: current) tail

    let result, _ = parse [] tokens
    result
////


let groupTokensPriority (tokens: Token list) (priority: int) =
    let rec parse (tokens: Token list) (priority: int) =
        match tokens with
        | (Scalar(Operator op) as opToken) :: [ right ] -> [ opToken; right ]
        | left :: (Scalar(Operator op) as opToken) :: right :: tail ->
            if op.Priority = priority then
                let g = (Group [ left; opToken; right ])
                (parse (g::tail) priority)
            else
                left :: opToken :: (parse (right :: tail) priority)
        | [] -> []
        | p -> p

    let r = parse tokens priority
    
    match r with
            | [Group g] -> g
            | _ -> r



let (|Op|_|) =
    function
    | Scalar(Operator op) -> Some op
    | _ -> None

let findLowestOperatorPriorityIndex (tokens) =
    tokens
    |> List.indexed
    |> Seq.filter (fun (i, _) -> i % 2 <> 0)
    |> Seq.map (function
        | i, Op op -> Some i, Some op.Priority
        | _ -> None, None)
    |> Seq.sortByDescending snd
    |> Seq.map fst



let rec findLastOperator (tokens: Token seq) =

    let tokens =
        match tokens |> Seq.toList with
        | [ Group g ] -> g
        | _ -> tokens |> Seq.toList
        |> groupTokensPriority <| 2

    
    let last = tokens |> Seq.last

    let right =
        match last with
        | Group g -> (findLastOperator g)
        | Scalar s -> Leaf(s)

    let skipLast = tokens.SkipLast(2)

    let left =
        match skipLast |> Seq.toList with
        | [ Scalar x ] -> x |> Leaf
        | [ Group g ] -> findLastOperator g
        | _ -> findLastOperator skipLast

    let operator =
        tokens
        |> Seq.findBack (function
            | Scalar(Operator _) -> true
            | _ -> false)

    let operator =
        match operator with
        | Scalar s ->
            match s with
            | Operator op -> op
            | _ -> failwith "todo"
        | Group _ -> failwith "todo"

    (AstNode.Operator operator, left, right) |> Node


let rec CalculateTree (tree: Tree<AstNode>) =
    match tree with
    | Leaf(Number n) -> Ok n
    | Node(Operator operator, left, right) ->
        match CalculateTree left, CalculateTree right with
        | Ok l, Ok r -> Ok(operator.Calculate l r)
        | _ -> Error "Incorrect abstract syntax tree"
    | _ -> Error "Incorrect abstract syntax tree"


let buildTree (tokens: string list) =
    let grouped = (groupTokens tokens)
    let lastOperator = findLastOperator (grouped)
    match CalculateTree lastOperator with
    | Ok resultValue -> resultValue
    | Error errorValue -> failwith errorValue


let main2 (input: string) =
    input
    |> getTokens
    |> Seq.toList
    |> buildTree
