open System.IO
open System

let fileName = fsi.CommandLineArgs[1]

let outputFileName = "out/main.rs"

let txt = File.ReadAllText fileName

type Operator =
    | Add
    | Subtract
    | Multiply
    | Divide

type Keyword = | Print

type Literal =
    | String of string
    | Number of int

type Token =
    | TokenKeyword of Keyword
    | TokenLiteral of Literal
    | TokenCallExpression of Keyword * Token list
    | TokenOperatorExpression of Operator * Token * Token

    | TokenUnit

let (|KeywordPattern|_|) (txt: string) =
    match txt with
    | "print" -> Some Print
    | _ -> None

let (|InvocationPattern|_|) (txt: string) =
    let parts = txt.Split(' ', 2) |> List.ofArray

    match parts with
    | [ KeywordPattern k; args ] -> Some((k, args))
    | _ -> None

let (|OperatorPattern|_|) (txt: string) =
    match txt.ToCharArray() |> Array.toList with
    | '+' :: tail -> Some(Add, tail)
    | ' ' :: '+' :: tail -> Some(Add, tail)
    | '-' :: tail -> Some(Subtract, tail)
    | ' ' :: '-' :: tail -> Some(Subtract, tail)
    | '*' :: tail -> Some(Multiply, tail)
    | ' ' :: '*' :: tail -> Some(Multiply, tail)
    | '/' :: tail -> Some(Divide, tail)
    | ' ' :: '/' :: tail -> Some(Divide, tail)
    | _ -> None
    |> Option.map (fun (op, tail) -> op, tail |> String.Concat |> _.TrimStart())

let (|EnclosedTextPattern|_|) (openChar: char) (closeChar: char) (txt: string) =
    if txt.StartsWith(string openChar) then
        let closeCharIndex = txt.IndexOf(closeChar, 1)

        if closeCharIndex > 0 then
            let enclosed = txt.Substring(1, closeCharIndex - 1)

            let remaining =
                if closeCharIndex + 1 < txt.Length then
                    txt.Substring(closeCharIndex + 1)
                else
                    ""

            Some(enclosed, remaining)
        else
            None
    else
        None

let (|NumberPattern|_|) (txt: string) =
    let parts = txt.Split(' ', 2) |> List.ofArray

    match parts with
    | [ numStr; tail ] when Int32.TryParse(numStr) |> fst -> Some(int numStr, tail)
    | [ numStr ] when Int32.TryParse(numStr) |> fst -> Some(int numStr, "")
    | _ -> None

let (|LiteralPattern|_|) (txt: string) =
    match txt with
    | EnclosedTextPattern ''' ''' (s, tail) -> s |> String |> (fun l -> (l, tail)) |> Some
    | NumberPattern(n, tail) -> n |> Number |> (fun l -> (l, tail)) |> Some
    | _ -> None

let rec parseTokens (txt: string) (prevToken: Token option) =
    match prevToken, txt with
    | Some l, OperatorPattern(op, LiteralPattern(r, tail)) -> [ TokenOperatorExpression(op, l, TokenLiteral r) ]
    | _, InvocationPattern(k, args) -> [ TokenCallExpression(k, parseTokens args None) ]
    | _, LiteralPattern(l, tail) -> [ TokenLiteral l; yield! parseTokens tail (Some(TokenLiteral l)) ]
    | _ -> []

let tokens = parseTokens txt None

let rec to_rust (tokens: Token list) =
    match tokens with
    | [] -> ""
    | TokenKeyword k :: rest ->
        let keyword_str =
            match k with
            | Print -> "println!"

        keyword_str + to_rust rest
    | TokenLiteral l :: rest ->
        let literal_str =
            match l with
            | String s -> $"\"{s}\""
            | Number n -> $"{n}i32"

        literal_str + to_rust rest
    | TokenCallExpression(Print, args) :: rest ->
        let str = to_rust args
        "{let s = " + str + "; println!(\"{}\", s)}" + to_rust rest
    | TokenOperatorExpression(o, l, r) :: rest ->
        let operator_str =
            match o with
            | Add -> "+"
            | Subtract -> "-"
            | Multiply -> "*"
            | Divide -> "/"

        "(" + to_rust [ l ] + operator_str + to_rust [ r ] + ")" + to_rust rest
    | TokenUnit :: rest -> to_rust rest

let wrapInMain (code: string) = $"fn main() {{\n{code}\n}}"

let rust_code = tokens |> to_rust |> wrapInMain

Directory.CreateDirectory "out" |> ignore

File.WriteAllText(outputFileName, rust_code)
