module Tests

open System
open SimpleAst.Ast
open SimpleAst.Ast2
open Xunit
open Xunit
open FsUnit.Xunit

[<Fact>]
let ``Complexer`` () =
    main2 "3 + 4 + ( 5 + 6 ) * (9 + 3 * (3 +2) - 100)*3"
        |> should equal ( -2501)
    
[<Fact>]
let ``Complexer2`` () =
    main2 "3 + (4 * 2 + 1) * 3 - 2 * (3*2) -7 * 1 + ( 5 + 6 ) * (9 + 3 * (3 +2) - 100)*3"
        |> should equal ( -2497)
    
[<Fact>]
let ``My test`` () =
    
    main2 "3 + 4 + ( 5 + 6 )"
        |> should equal ( 18)
    
    
    main2 "1 + 2 * 3"
        |> should equal ( 7)
    main2 "1 * 2 + 3"
        |> should equal ( 5)
    
    main2 "1 + 2 + 3"
        |> should equal ( 6)
        
    main2 "(1 + 2) * 3"
        |> should equal ( 9)
    main2 "3 + 4 + ( 5 + 6 * 2 ) + ( 3  * 3 )"
        |> should equal ( 33)
        
    main2 "3 + 4 + 5 + 6"
        |> should equal ( 18)
    
    main2 "3 + 55"
        |> should equal ( (3+55))
        
    main2 "1 + 2 + 3 + 4"
        |> should equal ( (10))
        
    main2 "1 - 2 + 3 - 4"
        |> should equal ( (-2))
        
    main2 "1 + 2 - 3 - 4"
        |> should equal ( (-4))
    main2 " 3 + 4      "
        |> should equal ( (7))
        
    main2 " 3 * 4      "
        |> should equal ( (12))
    main2 " 3 - 4      "
        |> should equal ( (-1))
    main2 " 100 / 90      "
        |> should equal ( (1))
