module ExtractRegexes exposing (run)

import Ansi.Color
import BackendTask exposing (BackendTask)
import BackendTask.Do as Do
import BackendTask.Extra
import BackendTask.File as File
import Elm.Parser
import Elm.Syntax.Declaration as Declaration exposing (Declaration)
import Elm.Syntax.Expression as Expression
import Elm.Syntax.File as File exposing (File)
import Elm.Syntax.Node exposing (Node(..))
import Elm.Syntax.Range as Range
import FastSet as Set exposing (Set)
import FatalError exposing (FatalError)
import Json.Encode
import Pages.Script as Script exposing (Script)


inputs : String
inputs =
    "../elm-dedup-project/repos/*/*/*/src/**/*.elm"


run : Script
run =
    Script.withoutCliOptions task


task : BackendTask FatalError ()
task =
    Do.glob inputs <| \files ->
    Do.do
        (files
            |> List.sort
            |> List.map extractFromFile
            |> BackendTask.Extra.combine
        )
    <| \extracted ->
    Do.allowFatal
        (Script.writeFile
            { path = "extracted.txt"
            , body =
                mergeSets extracted
                    |> Set.toList
                    |> List.map escape
                    |> String.join "\n"
            }
        )
    <| \_ ->
    Do.noop


escape : String -> String
escape s =
    s
        |> Json.Encode.string
        |> Json.Encode.encode 0
        |> String.slice 1 -1


logMessage : String -> Message -> BackendTask FatalError ()
logMessage filename info =
    let
        logWarningWithLocation : { a | row : Int } -> String -> BackendTask error ()
        logWarningWithLocation location message =
            Script.log (Ansi.Color.fontColor Ansi.Color.yellow message ++ " " ++ filename ++ ":" ++ String.fromInt location.row)

        logError : String -> BackendTask error ()
        logError message =
            Script.log (Ansi.Color.fontColor Ansi.Color.red message ++ " " ++ filename)
    in
    case info of
        RawRegexFromString location ->
            logWarningWithLocation location "Raw Regex.fromString"

        RawRegexFromStringWith location ->
            logWarningWithLocation location "Raw Regex.fromStringWith"

        CouldNotParseFile ->
            Do.do (logError "Could not parse file") <| \_ ->
            -- Do.command "elm" [ "make", filename ] <| \_ ->
            Do.noop


type alias Regex =
    String


type Message
    = RawRegexFromString Range.Location
    | RawRegexFromStringWith Range.Location
    | CouldNotParseFile


extractFromFile : String -> BackendTask FatalError (Set Regex)
extractFromFile filename =
    Do.allowFatal (File.rawFile filename) <| \content ->
    let
        ( extracted, messages ) =
            case Elm.Parser.parseToFile content of
                Err _ ->
                    ( Set.empty, [ CouldNotParseFile ] )

                Ok parsed ->
                    extractFromParsed parsed
    in
    Do.each messages (logMessage filename) <| \_ ->
    BackendTask.succeed extracted


extractFromParsed : File -> ( Set Regex, List Message )
extractFromParsed file =
    extractAndCombine extractFromDeclaration file.declarations


extractAndCombine :
    (a
     -> ( Set Regex, List Message )
    )
    -> List a
    -> ( Set Regex, List Message )
extractAndCombine extractor list =
    list
        |> List.map extractor
        |> combineExtracted


extractFromDeclaration : Node Declaration -> ( Set Regex, List Message )
extractFromDeclaration (Node _ declaration) =
    case declaration of
        Declaration.FunctionDeclaration function ->
            extractFromFunction function.declaration

        _ ->
            ( Set.empty, [] )


extractFromFunction : Node Expression.FunctionImplementation -> ( Set Regex, List Message )
extractFromFunction (Node _ implementation) =
    extractFromExpression implementation.expression


extractFromExpression : Node Expression.Expression -> ( Set Regex, List Message )
extractFromExpression (Node range expression) =
    case expression of
        Expression.FunctionOrValue [ "Regex" ] "fromString" ->
            ( Set.empty, [ RawRegexFromString range.start ] )

        Expression.FunctionOrValue [ "Regex" ] "fromStringWith" ->
            ( Set.empty, [ RawRegexFromStringWith range.start ] )

        Expression.Application cs ->
            extractFromApplication cs

        Expression.OperatorApplication "|>" _ f (Node _ (Expression.Application t)) ->
            extractFromApplication (t ++ [ f ])

        Expression.OperatorApplication "|>" _ f t ->
            extractFromApplication [ t, f ]

        Expression.OperatorApplication _ _ l r ->
            extractAndCombine extractFromExpression [ l, r ]

        Expression.IfBlock c t f ->
            extractAndCombine extractFromExpression [ c, t, f ]

        Expression.Negation c ->
            extractFromExpression c

        Expression.TupledExpression cs ->
            extractAndCombine extractFromExpression cs

        Expression.ParenthesizedExpression c ->
            extractFromExpression c

        Expression.LetExpression letExpr ->
            combineExtracted
                (extractFromExpression letExpr.expression
                    :: List.map extractFromLetDeclaration letExpr.declarations
                )

        Expression.CaseExpression c ->
            extractAndCombine extractFromExpression (c.expression :: List.map caseToExpression c.cases)

        Expression.LambdaExpression lambda ->
            extractFromExpression lambda.expression

        Expression.RecordExpr cs ->
            cs
                |> List.map recordSetterToExpression
                |> extractAndCombine extractFromExpression

        Expression.ListExpr cs ->
            extractAndCombine extractFromExpression cs

        Expression.RecordAccess c _ ->
            extractFromExpression c

        Expression.RecordUpdateExpression _ cs ->
            cs
                |> List.map recordSetterToExpression
                |> extractAndCombine extractFromExpression

        _ ->
            ( Set.empty, [] )


extractFromApplication : List (Node Expression.Expression) -> ( Set Regex, List Message )
extractFromApplication cs =
    case cs of
        [ Node _ (Expression.FunctionOrValue [ "Regex" ] "fromString"), Node _ (Expression.Literal regex) ] ->
            ( Set.singleton regex, [] )

        [ Node _ (Expression.FunctionOrValue [ "Regex" ] "fromStringWith"), _, Node _ (Expression.Literal regex) ] ->
            ( Set.singleton regex, [] )

        _ ->
            extractAndCombine extractFromExpression cs


extractFromLetDeclaration : Node Expression.LetDeclaration -> ( Set Regex, List Message )
extractFromLetDeclaration (Node _ declaration) =
    case declaration of
        Expression.LetDestructuring _ e ->
            extractFromExpression e

        Expression.LetFunction f ->
            extractFromFunction f.declaration


recordSetterToExpression : Node Expression.RecordSetter -> Node Expression.Expression
recordSetterToExpression (Node _ ( _, c )) =
    c


caseToExpression : Expression.Case -> Node Expression.Expression
caseToExpression ( _, e ) =
    e


combineExtracted :
    List
        ( Set Regex, List Message )
    -> ( Set Regex, List Message )
combineExtracted extracted =
    let
        ( strings, infos ) =
            List.unzip extracted
    in
    ( mergeSets strings, List.concat infos )


mergeSets : List (Set comparable) -> Set comparable
mergeSets sets =
    case sets of
        [ x ] ->
            x

        [] ->
            Set.empty

        _ ->
            List.foldl Set.union Set.empty sets
