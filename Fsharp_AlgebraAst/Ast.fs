//my first attempt
module SimpleAst.Ast

open System.Collections.Generic
open System.Linq

let tryParseInt (s: string) =
    match System.Int32.TryParse s with
    | true, v -> Some v
    | false, _ -> None

let binaryTerms (twoTerms: string array) =
    match twoTerms with
    | [| first; second |] -> Option.map2 (fun f s -> f, s) (tryParseInt first) (tryParseInt second)
    | _ -> None

type Operator =
    | Addition
    | Subtract
    | Multiply
    | Divide
    | OpeningParenthesis
    | ClosingParenthesis

type TreeNode =
    | Opr of Operator
    | Num of int

type Tree<'T> =
    | Node of value: 'T * left: Tree<'T> * right: Tree<'T>
    | Leaf of value: 'T
    | Empty

let operatorString (o: Operator) =
    match o with
    | Operator.Addition -> '+'
    | Operator.Subtract -> '-'
    | Operator.Multiply -> '*'
    | Operator.Divide -> '/'
    | Operator.OpeningParenthesis -> '('
    | Operator.ClosingParenthesis -> ')'

let stringToOperator (s: string) =
    match s with
    | "+" -> Some(Opr Operator.Addition)
    | "-" -> Some(Opr Operator.Subtract)
    | "*" -> Some(Opr Operator.Multiply)
    | "/" -> Some(Opr Operator.Divide)
    | "(" -> Some(Opr Operator.OpeningParenthesis)
    | ")" -> Some(Opr Operator.ClosingParenthesis)
    | s -> tryParseInt s |> Option.map Num

let operatorFunction (o: Operator) (f) (s) =
    match o with
    | Operator.Addition -> f + s
    | Operator.Subtract -> f - s
    | Operator.Multiply -> f * s
    | Operator.Divide -> f / s


///  3 + 4 - 8 * 2
/// (3 + 2) + (4 - 8) * 2
let Parse (expression: int) (remaining: string) (operator: Operator) =
    Option.map2 (fun f s -> f, s) (Some expression) (tryParseInt remaining)
    |> Option.map (fun (first, second) -> operatorFunction operator first second)

let getOperators (input: string) =
    input |> _.Split(' ') |> Seq.map stringToOperator |> Seq.choose id

let rec Precedent (treeNodes: TreeNode array) =
    let startIdx = treeNodes
                   |> Array.tryFindIndex (fun x -> x = Opr Operator.OpeningParenthesis)
    
    let endIdx = treeNodes
                   |> Array.tryFindIndexBack (fun x -> x = Opr Operator.ClosingParenthesis)
    match (startIdx, endIdx) with
    | (None, None) -> treeNodes
    | (Some startIdx, Some endIdx) ->
        let a = Precedent treeNodes[startIdx..endIdx]
        
        a
    | _ -> failwith "todo"

let findOpeningParenthesis (treeNodes: TreeNode array) (i: int) =
    let rec search idx depth =
        if idx < 0 then
            None
        else
            match treeNodes[idx] with
            | Opr OpeningParenthesis ->
                let depth = depth - 1
                if depth = 0 then
                    Some idx
                else
                    search (idx-1) depth
            | Opr ClosingParenthesis -> search (idx-1) (depth + 1)
            | Num _ | Opr _ -> search (idx-1) depth
    search i 0

let realOperator (treeNode) =
    match treeNode with
    | Opr Addition | Opr Subtract | Opr Multiply | Opr Divide -> true
    | _ -> false


let rec GenerateTree (treeNodes: TreeNode array) (i: int)  : Tree<TreeNode>=
    let operator =
        match treeNodes[i - 1] with
        | Opr ClosingParenthesis | Num _->
            let openingParenthesisIndex = (findOpeningParenthesis treeNodes (i)).Value
            treeNodes[openingParenthesisIndex - 1]
        | Opr o -> Opr o

    let (right, i)=
        match treeNodes[i] with
        | Opr ClosingParenthesis ->
            let openingParenthesisIndex = (findOpeningParenthesis treeNodes (i)).Value
            let subTreeNode = treeNodes[(openingParenthesisIndex+1)..(i)]
            (GenerateTree subTreeNode (subTreeNode.Length - 2), openingParenthesisIndex)
        | d -> (Leaf(d),i)

    let left =
        match treeNodes[i-2] with
        | Num num when i-2 = 0 ->
                Leaf(Num num)
        | _ -> GenerateTree treeNodes (i - 2)
    Node(operator, left, right)

//    if i = 1 then
//        Node(operator, left, right)
//    else
//        Node(operator, GenerateTree treeNodes (i - 2), right)


let AstBuilder (treeNodes: TreeNode seq) =
    ///todo validator
    if (List treeNodes).Count % 2 = 0 then
        None
    else
        //let myTree = Node(10, Node(5, Leaf(2), Leaf(7)), Node(15, Leaf(3), Leaf(20)))
        Some 32

let rec getAllValues (tree: Tree<TreeNode>) =
    match tree with
    | Leaf (Num v) -> v
    | Node (Opr v, (Leaf (Num left)), (Leaf (Num right))) ->
        operatorFunction v left right
    | Node (Opr v, left, right) ->
        let left = getAllValues left
        let right = getAllValues right 
        operatorFunction v left right
    
    
let AstStart (input: string) =
    let ops = getOperators input
    let ops = Array.ofSeq ops
    let r = GenerateTree (Array.ofSeq ops) (ops.Length - 1)
    let rr = getAllValues r
    Some rr
