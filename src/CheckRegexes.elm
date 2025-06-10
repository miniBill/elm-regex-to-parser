module CheckRegexes exposing (run)

import BackendTask exposing (BackendTask)
import BackendTask.Do as Do
import BackendTask.File as File
import FatalError exposing (FatalError)
import Json.Decode
import Pages.Script as Script exposing (Script)
import Regex
import Result.Extra


run : Script
run =
    Script.withoutCliOptions task


task : BackendTask FatalError ()
task =
    Do.allowFatal (File.rawFile "extracted.txt") <| \extracted ->
    let
        decoded : BackendTask FatalError (List String)
        decoded =
            extracted
                |> String.lines
                |> Result.Extra.combineMap
                    (\regex ->
                        ("\"" ++ regex ++ "\"")
                            |> Json.Decode.decodeString Json.Decode.string
                            |> Result.mapError
                                (\_ -> FatalError.fromString ("Could not decode regex: \"" ++ regex ++ "\""))
                    )
                |> BackendTask.fromResult
    in
    Do.do decoded <| \regexes ->
    let
        wrongs =
            List.filter
                (\regex ->
                    Regex.fromString regex == Nothing
                )
                regexes
    in
    Do.each wrongs (\wrong -> Script.log ("Wrong regex: " ++ wrong)) <| \_ ->
    Do.noop
