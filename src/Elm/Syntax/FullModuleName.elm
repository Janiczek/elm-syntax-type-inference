module Elm.Syntax.FullModuleName exposing
    ( FullModuleName
    , fromDotted
    , fromModuleName
    , fromModuleName_
    , toModuleName
    , toString
    )

import Elm.Syntax.ModuleName exposing (ModuleName)
import Elm.Syntax.ModuleName.Extra as ModuleNameExtra
import NonemptyList exposing (NonemptyList)


type alias FullModuleName =
    NonemptyList String


{-|

    ["Platform","Cmd"] -> Just ("Platform", ["Cmd"])
    [] -> Nothing

-}
fromModuleName : ModuleName -> Maybe FullModuleName
fromModuleName =
    NonemptyList.fromList


{-|

    "Foo" -> ("Foo", [])

-}
fromString : String -> FullModuleName
fromString =
    NonemptyList.singleton


{-|

    ["Platform","Cmd"] -> ("Platform", ["Cmd"])
    [] -> ("<BUG> The file didn't have a proper module name", [])

-}
fromModuleName_ : ModuleName -> FullModuleName
fromModuleName_ moduleName =
    case fromModuleName moduleName of
        Just fullModuleName ->
            fullModuleName

        Nothing ->
            fromString "<BUG> The file didn't have a proper module name"


{-|

    "Platform.Cmd" -> ("Platform", ["Cmd"])

-}
fromDotted : String -> FullModuleName
fromDotted dotted =
    fromModuleName_ (ModuleNameExtra.fromDotted dotted)


{-|

    ("Platform", ["Cmd"]) -> ["Platform","Cmd"]

-}
toModuleName : FullModuleName -> ModuleName
toModuleName =
    NonemptyList.toList


{-|

    ("Platform", ["Cmd"]) -> "Platform.Cmd"

-}
toString : FullModuleName -> String
toString fullModuleName =
    ModuleNameExtra.toString (toModuleName fullModuleName)
