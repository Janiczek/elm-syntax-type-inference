module TypeInferenceTests exposing (suite)

import Dict exposing (Dict)
import Elm.Docs
import Elm.Syntax.Declaration as Declaration
import Elm.Syntax.File exposing (File)
import Elm.Syntax.FullModuleName as FullModuleName exposing (FullModuleName)
import Elm.Syntax.Module as Module
import Elm.Syntax.ModuleName exposing (ModuleName)
import Elm.Syntax.Node as Node exposing (Node)
import Elm.Syntax.Range exposing (Range)
import Elm.Type
import Elm.TypeInference exposing (Dependency)
import Elm.TypeInference.InferError exposing (InferError, InferErrorDetails(..))
import Elm.TypeInference.ModuleIds as ModuleIds exposing (ModuleId)
import Elm.TypeInference.ProjectError as ProjectError
import Elm.TypeInference.State as State
import Elm.TypeInference.SubstitutionMap as SubstitutionMap
import Elm.TypeInference.Type as Type exposing (PackageName, Type(..))
import Elm.TypeInference.Type.Internal as TypeI exposing (MonoType)
import Elm.TypeInference.TypeVar as TypeVar exposing (TypeVar)
import Elm.TypeInference.Unify as Unify exposing (TypeAlias)
import Expect
import String.ExtraExtra
import Test exposing (Test)
import Tests.Elm.TypeInference.Fixture.ElmCore as CoreFixture
import Tests.Elm.TypeInference.Helpers
    exposing
        ( TestError(..)
        , buildMainModuleProject
        , buildProject
        , getDeclType
        , getDeclTypeAndProject
        , getDeclTypeWithDeps
        , getDeclTypeWithDirectAndDeps
        , getDeclTypeWithPackage
        , getExprType
        , getExprTypeWithDeps
        , parseModules
        )


suite : Test
suite =
    Test.describe "Elm.TypeInference"
        [ inferSuite
        , parenthesizedTest
        , unifyAliasSuite
        , aliasPreservedInInferredTypesSuite
        , expandSuite
        , nestedExtensibleAliasRegression
        , comparableAliasedTupleRegression
        , substitutionMapCompressionSuite
        , linkToRankSuite
        , composeCycleRegression
        , instantiateIdCollisionRegression
        , bindingGroupSuite
        , dependenciesSuite
        , glslSuite
        , shaderAnnotationSuite
        , largeInputsSuite
        , doublingChainRegression
        , importedTypeInferredProperly
        , infiniteLoopRegression
        , aliasParamNameCollisionRegression
        , preferredTypeVarNamesFromTypeDeclarations
        , letBoundTypeVarNamesMatchEnclosingDeclarationRegression
        , letBoundTypeVarReusesNonInterferingNamesRegression
        , letBoundTypeVarNamesAreValidAnnotationsRegression
        , recordConstructorFunctionRegression
        , unionConstructorReexposeRegression
        , recordConstructorReexposeRegression
        , unexposedUnionConstructorIsntFound
        , letErrorsNameTheEnclosingDeclaration
        , unionConstructorShadowedByAliasRegression
        , selectiveUnionImportRegression
        , importWithSpecificExposes
        , duplicateImportAliasRegression
        , duplicateImportAliasValueRegression
        , shadowedListRegression
        , extensibleRecordRegression
        , extensibleAliasOverlapRegression
        , customUnionExtensibleAccessRegression
        , annotationsCheckedAgainstBodiesSuite
        , rangeContractSuite
        , publicBoundarySuite
        , publicSurfaceLeakSuite
        , kernelSuite
        , effectSuite
        , lazyProjectSuite
        ]


testExpr : ( String, Result InferError Type -> Bool ) -> Test
testExpr ( exprCode, predicate ) =
    let
        trimmedExprCode : String
        trimmedExprCode =
            String.ExtraExtra.multilineInput exprCode
    in
    Test.test trimmedExprCode <|
        \() ->
            case getExprType trimmedExprCode of
                Err (CouldntInfer err) ->
                    predicate (Err err)
                        |> Expect.equal True
                        |> Expect.onFail ("Has failed in a bad way: " ++ Debug.toString err)

                Err (MissingDependencySources needed) ->
                    Expect.fail ("Has failed (but shouldn't): missing dependency sources: " ++ Debug.toString needed)

                Ok type_ ->
                    predicate (Ok type_)
                        |> Expect.equal True
                        |> Expect.onFail ("Has inferred a bad type: " ++ Type.toString type_)

                Err err ->
                    Expect.fail <| "Has failed (but shouldn't): " ++ Debug.toString err


is : Type -> Result InferError Type -> Bool
is expected actual =
    Ok expected == actual


fails : Result InferError Type -> Bool
fails actual =
    case actual of
        Err _ ->
            True

        Ok _ ->
            False


isNumber : Result InferError Type -> Bool
isNumber actual =
    case actual of
        Ok (Type.TypeVar name) ->
            name
                |> String.startsWith "number"

        _ ->
            False


isList :
    (Result InferError Type -> Bool)
    -> Result InferError Type
    -> Bool
isList innerCheck actual =
    case actual of
        Ok (Type.List inner) ->
            innerCheck (Ok inner)

        _ ->
            False


isMaybe :
    (Result InferError Type -> Bool)
    -> Result InferError Type
    -> Bool
isMaybe innerCheck actual =
    case actual of
        Ok (Type.Named { name, arguments }) ->
            case ( name, arguments ) of
                ( "Maybe", [ inner ] ) ->
                    innerCheck (Ok inner)

                _ ->
                    False

        _ ->
            False


isTuple :
    (Result InferError Type -> Bool)
    -> (Result InferError Type -> Bool)
    -> Result InferError Type
    -> Bool
isTuple check1 check2 actual =
    case actual of
        Ok (Type.Tuple2 t1 t2) ->
            check1 (Ok t1)
                && check2 (Ok t2)

        _ ->
            False


isFunction :
    (Result InferError Type -> Bool)
    -> (Result InferError Type -> Bool)
    -> Result InferError Type
    -> Bool
isFunction fromCheck toCheck actual =
    case actual of
        Ok (Type.Function { from, to }) ->
            fromCheck (Ok from) && toCheck (Ok to)

        _ ->
            False


isFunctionWithSignature : String -> Result InferError Type -> Bool
isFunctionWithSignature signature actual =
    case actual of
        Ok ((Type.Function _) as type_) ->
            let
                actualSignature : String
                actualSignature =
                    Type.toString type_
            in
            signature == actualSignature

        _ ->
            False


isVar : Result InferError Type -> Bool
isVar actual =
    case actual of
        Ok (Type.TypeVar _) ->
            True

        _ ->
            False


isRecord :
    List ( String, Result InferError Type -> Bool )
    -> Result InferError Type
    -> Bool
isRecord fieldChecks actual =
    case actual of
        Ok (Type.Record { fields }) ->
            List.all
                (\( field, check ) ->
                    case Dict.get field fields of
                        Nothing ->
                            False

                        Just fieldType ->
                            check (Ok fieldType)
                )
                fieldChecks

        _ ->
            False


isExtensibleRecord :
    List ( String, Result InferError Type -> Bool )
    -> Result InferError Type
    -> Bool
isExtensibleRecord fieldChecks actual =
    case actual of
        Ok (Type.ExtensibleRecord r) ->
            List.all
                (\( field, check ) ->
                    case Dict.get field r.fields of
                        Nothing ->
                            False

                        Just fieldType ->
                            check (Ok fieldType)
                )
                fieldChecks

        _ ->
            False


{-| Like `isExtensibleRecord`, but doesn't care about order of ext.record nesting
-}
isExtensibleRecordWithFields :
    List ( String, Result InferError Type -> Bool )
    -> Result InferError Type
    -> Bool
isExtensibleRecordWithFields fieldChecks actual =
    case actual of
        Ok (Type.ExtensibleRecord er) ->
            List.all
                (\( field, check ) ->
                    case Dict.get field er.fields of
                        Nothing ->
                            False

                        Just fieldType ->
                            check (Ok fieldType)
                )
                fieldChecks

        _ ->
            False


type alias ShaderFields =
    { attributes : List ( String, Type )
    , uniforms : List ( String, Type )
    , varyings : List ( String, Type )
    }


emptyShader : ShaderFields
emptyShader =
    { attributes = []
    , uniforms = []
    , varyings = []
    }


isShader : ShaderFields -> Result InferError Type -> Bool
isShader expected actual =
    case actual of
        Ok (Type.WebGLShader shader) ->
            isShaderSet expected.attributes shader.attributes
                && isShaderSet expected.uniforms shader.uniforms
                && isShaderSet expected.varyings shader.varyings

        _ ->
            False


isShaderSet : List ( String, Type ) -> Type -> Bool
isShaderSet expected actual =
    case expected of
        [] ->
            True

        _ ->
            case actual of
                Type.Record { fields } ->
                    fields == Dict.fromList expected

                Type.ExtensibleRecord { fields } ->
                    fields == Dict.fromList expected

                _ ->
                    False


goodExprs : List ( String, Result InferError Type -> Bool )
goodExprs =
    [ ( "()", is Unit )
    , ( "123", isNumber )
    , ( "0x123", isNumber )
    , ( "42.0", is Float )
    , ( "-123", isNumber )
    , ( "-0x123", isNumber )
    , ( "-123.0", is Float )
    , ( "\"ABC\"", is String )
    , ( "'A'", is Char )
    , ( "(42.0)", is Float )
    , ( "('a', ())", is (Type.Tuple2 Char Unit) )
    , ( "('a', (), 123.4)", is (Type.Tuple3 Char Unit Float) )
    , ( "[1.0, 2.0, 3.0]", isList (is Float) )
    , ( "[1, 2, 3.0]", isList (is Float) )
    , ( "[1.0, 2, 3]", isList (is Float) )
    , ( "[1, 2, 3]", isList isNumber )
    , ( "[(1,'a'),(2,'b')]", isList (isTuple isNumber (is Char)) )
    , ( "\\x -> 1", isFunction isVar isNumber )
    , ( "\\x -> x", isFunctionWithSignature "a -> a" )
    , ( "\\x y -> x", isFunctionWithSignature "a -> b -> a" )
    , ( "\\x y -> y", isFunctionWithSignature "a -> b -> b" )
    , ( "\\x y -> 1", isFunction isVar (isFunction isVar isNumber) )
    , ( "\\() -> 1", isFunction (is Unit) isNumber )
    , ( "\\x () -> 1", isFunction isVar (isFunction (is Unit) isNumber) )
    , ( "\\() x -> 1", isFunction (is Unit) (isFunction isVar isNumber) )
    , ( "\\(x, y) -> x", isFunction (isTuple isVar isVar) isVar )
    , ( "\\(x, y) -> y", isFunction (isTuple isVar isVar) isVar )
    , ( "{}", isRecord [] )
    , ( "{a = 1}", isRecord [ ( "a", isNumber ) ] )
    , ( "{a = 1, b = ()}", isRecord [ ( "a", isNumber ), ( "b", is Unit ) ] )
    , ( ".a", isFunction (isExtensibleRecord [ ( "a", isVar ) ]) isVar )
    , ( "let record = { a = 1 } in record.a", isNumber )
    , ( "\\record -> record.a", isFunction (isExtensibleRecord [ ( "a", isVar ) ]) isVar )
    , ( ".a {a = 1}", isNumber )
    , ( "(\\x -> x) 1", isNumber )
    , ( "(\\x y -> x) 1 2", isNumber )
    , ( "(\\x y -> x) 1", isFunction isVar isNumber )
    , ( "(\\x y -> y) 1", isFunction isVar isVar )
    , ( "let x = 1 in x", isNumber )
    , ( "let x = 1 in ()", is Unit )
    , ( "let id x = x in id", isFunctionWithSignature "a -> a" )
    , ( "\\f x -> (f x).a", isFunction (isFunction isVar (isExtensibleRecord [ ( "a", isVar ) ])) (isFunction isVar isVar) )
    , ( "case 1 of\n    1 -> 'a'\n    _ -> 'b'", is Char )
    , ( "case ('a', 'b') of\n    ( x, _ ) -> x", is Char )
    , -- Extensible record - two usages, final record must satisfy both
      ( "\\r -> (r.a, r.b)", isFunction (isExtensibleRecordWithFields [ ( "a", isVar ), ( "b", isVar ) ]) (isTuple isVar isVar) )
    , -- Extensible record works with more complex types
      ( "\\r -> ( r.a, [ r.a, 1.0 ] )", isFunction (isExtensibleRecordWithFields [ ( "a", is Float ) ]) (isTuple (is Float) (isList (is Float))) )
    , -- Let-polymorphism: `id` is used with two different types
      ( "let id x = x in (id 1, id ())", isTuple isNumber (is Unit) )
    , ( "let const x y = x in (const 1 'a', const () \"b\")", isTuple isNumber (is Unit) )
    , -- Nested generalization
      ( "let f x = x in let g y = f y in (g 1, g ())", isTuple isNumber (is Unit) )
    , -- Self-recursion doesn't block generalization
      ( "let loop x = loop x in (loop 1, loop ())", isTuple isVar isVar )
    , -- elm-visualization Force example
      ( "let ent = {x=1,y=2} in { ent | x = ent.x, y = ent.y }", isRecord [ ( "x", isNumber ), ( "y", isNumber ) ] )
    , ( "\\ent -> { ent | x = ent.x, y = ent.y }"
      , isFunction
            (isExtensibleRecordWithFields [ ( "x", isVar ), ( "y", isVar ) ])
            (isExtensibleRecordWithFields [ ( "x", isVar ), ( "y", isVar ) ])
      )
    , ( "(\\ent -> { ent | x = ent.x, y = ent.y }) {x = 1, y = 2}"
      , isRecord [ ( "x", isNumber ), ( "y", isNumber ) ]
      )
    , -- Annotations are trusted, not checked. We assume `elm make` passes.
      -- This allows having eg. `Float` instead of `number` literals.
      ( """
        let
            x : Float
            x = 1
        in
        x
        """
      , is Float
      )
    , -- Record update on a closed record stays closed (doesn't become extensible)
      ( """
        let
            record = { a = 1, b = 'x' }
        in
        { record | a = 2.5 }
        """
      , isRecord [ ( "a", is Float ), ( "b", is Char ) ]
      )
    , ( """
        let
            setA r = { r | a = 1.0 }
        in
        setA { a = 2, b = 'x' }
        """
      , isRecord [ ( "a", is Float ), ( "b", is Char ) ]
      )
    , ( "\\record -> { record | a = 1.0 }"
      , isFunction
            (isExtensibleRecordWithFields [ ( "a", is Float ) ])
            (isExtensibleRecordWithFields [ ( "a", is Float ) ])
      )
    ]


badExprs : List ( String, Result InferError Type -> Bool )
badExprs =
    [ ( "[1, ()]", fails )
    , ( "fn 1", fails )
    , ( "\\x -> y", fails )
    , ( "(\\x y -> x) 1 2 3", fails )
    , ( "let x = 1 in y", fails )
    , ( "case 1 of\n    'a' -> 1\n    _ -> 2", fails ) -- pattern doesn't match scrutinee
    , ( "case 1 of\n    1 -> 'a'\n    _ -> 2", fails ) -- branch bodies disagree
    , ( "\\r -> ( [ r.a, 1.0 ], [ r.a, 'x' ] )", fails ) -- `r.a` forced to both Float and Char via row unification
    , ( "let a = (\\x -> x) 1 in x", fails ) -- inner scope must not leak
    , -- updating a field the record doesn't have
      ( """
        let
            record = { a = 1 }
        in
        { record | b = 2 }
        """
      , fails
      )
    , -- updating a field with a different type
      ( """
        let
            record = { a = 'x' }
        in
        { record | a = 1.0 }
        """
      , fails
      )
    , ( "(\\y -> (\\x -> x) y) x", fails )
    , ( "\\f -> (f 1, f ())", fails ) -- Lambdas don't generalize, only let-polymorphism does
    , ( "\\f -> let g = f in (g 1, g ())", fails )
    , ( "let f x = (f 1, f ()) in f", fails )
    ]


inferSuite : Test
inferSuite =
    Test.describe "infer"
        [ Test.describe "good expressions" (List.map testExpr goodExprs)
        , Test.describe "bad expressions" (List.map testExpr badExprs)
        , subexpressionsSuite
        ]


parenthesizedTest : Test
parenthesizedTest =
    Test.describe "e == (e)" <|
        List.map
            (\( expr, _ ) ->
                Test.test expr <|
                    \() ->
                        getExprType ("(" ++ expr ++ ")")
                            |> Expect.equal (getExprType expr)
            )
            goodExprs


subexpressionsSuite : Test
subexpressionsSuite =
    Test.describe "subexpressions"
        [ Test.test "the `2` in `main = [1.0, 2]` is a Float" <|
            \() ->
                case
                    """module Main exposing (main)

main = [1.0, 2]"""
                        |> buildMainModuleProject
                of
                    Err err ->
                        Expect.fail ("Should infer: " ++ Debug.toString err)

                    Ok ( _, proj ) ->
                        Elm.TypeInference.getType [ "Main" ]
                            { start = { row = 3, column = 14 }
                            , end = { row = 3, column = 15 }
                            }
                            proj
                            |> Tuple.first
                            |> Result.mapError CouldntInfer
                            |> Expect.equal (Ok Float)
        , Test.test "a top-level function reports its function type, not its body's" <|
            \() ->
                case
                    """module Main exposing (main)

main x = x"""
                        |> buildMainModuleProject
                of
                    Err err ->
                        Expect.fail ("Should infer: " ++ Debug.toString err)

                    Ok ( _, proj ) ->
                        Elm.TypeInference.getType [ "Main" ]
                            { start = { row = 3, column = 1 }
                            , end = { row = 3, column = 11 }
                            }
                            proj
                            |> Tuple.first
                            |> Result.mapError CouldntInfer
                            |> Result.map Type.toString
                            |> Expect.equal (Ok "a -> a")
        ]


rangeContractSuite : Test
rangeContractSuite =
    Test.describe "getType ranges"
        [ Test.test "exact declaration range hits, shifted range misses" <|
            \() ->
                --     123456789
                --     main = 1
                --     ^^^^^^^^ exact declaration range (cols 1-9): hits
                --      ^^^^^^^ shifted by one column (cols 2-9): misses
                let
                    source : String
                    source =
                        """module Main exposing (main)

main = 1"""
                in
                case buildMainModuleProject source of
                    Err err ->
                        Expect.fail ("Should infer: " ++ Debug.toString err)

                    Ok ( _, proj ) ->
                        Expect.all
                            [ \_ ->
                                Elm.TypeInference.getType [ "Main" ]
                                    { start = { row = 3, column = 1 }
                                    , end = { row = 3, column = 9 }
                                    }
                                    proj
                                    |> Tuple.first
                                    |> Expect.ok
                            , \_ ->
                                Elm.TypeInference.getType [ "Main" ]
                                    { start = { row = 3, column = 2 }
                                    , end = { row = 3, column = 9 }
                                    }
                                    proj
                                    |> Tuple.first
                                    |> expectRangeNotFound
                            ]
                            ()
        , Test.test "record-literal field-name nodes carry the field value's type" <|
            \() ->
                --     00000000011111111112222222
                --     12345678901234567890123456
                --     main = { a = 1, b = 'x' }
                --              ^             field `a` (cols 10-11)
                --                     ^      field `b` (cols 17-18; value `'x'` is cols 21-24)
                let
                    source : String
                    source =
                        """module Main exposing (main)

main = { a = 1, b = 'x' }"""
                in
                case source |> buildMainModuleProject of
                    Err err ->
                        Expect.fail ("Should infer: " ++ Debug.toString err)

                    Ok ( _, proj ) ->
                        Expect.all
                            [ \_ ->
                                Elm.TypeInference.getType [ "Main" ]
                                    { start = { row = 3, column = 10 }
                                    , end = { row = 3, column = 11 }
                                    }
                                    proj
                                    |> Tuple.first
                                    |> Result.map isNumberLikeResult
                                    |> Expect.equal (Ok True)
                            , \_ ->
                                Elm.TypeInference.getType [ "Main" ]
                                    { start = { row = 3, column = 17 }
                                    , end = { row = 3, column = 18 }
                                    }
                                    proj
                                    |> Tuple.first
                                    |> Expect.equal (Ok Char)
                            ]
                            ()
        , Test.test "record-update field-name nodes carry the field value's type" <|
            \() ->
                --     000000000111111111122222222
                --     123456789012345678901234567
                --     main rec = { rec | a = 1 }
                --                        ^       field `a` (cols 20-21; value `1` is col 24)
                let
                    source : String
                    source =
                        """module Main exposing (main)

main rec = { rec | a = 1 }"""
                in
                case source |> buildMainModuleProject of
                    Err err ->
                        Expect.fail ("Should infer: " ++ Debug.toString err)

                    Ok ( _, proj ) ->
                        Elm.TypeInference.getType [ "Main" ]
                            { start = { row = 3, column = 20 }
                            , end = { row = 3, column = 21 }
                            }
                            proj
                            |> Tuple.first
                            |> Result.map isNumberLikeResult
                            |> Expect.equal (Ok True)
        , Test.test "signature node and signature name node share the declared type (top-level)" <|
            \() ->
                --     00000000011
                --     12345678901
                --     main : Int
                --     ^^^^^^^^^^ signature node (row 3, cols 1-11)
                --     ^^^^       signature name node (row 3, cols 1-5)
                --     main = 1
                let
                    source : String
                    source =
                        """module Main exposing (main)

main : Int
main = 1"""
                in
                case source |> buildMainModuleProject of
                    Err err ->
                        Expect.fail ("Should infer: " ++ Debug.toString err)

                    Ok ( _, proj ) ->
                        Expect.all
                            [ \_ ->
                                Elm.TypeInference.getType [ "Main" ]
                                    { start = { row = 3, column = 1 }
                                    , end = { row = 3, column = 11 }
                                    }
                                    proj
                                    |> Tuple.first
                                    |> Expect.equal (Ok Int)
                            , \_ ->
                                Elm.TypeInference.getType [ "Main" ]
                                    { start = { row = 3, column = 1 }
                                    , end = { row = 3, column = 5 }
                                    }
                                    proj
                                    |> Tuple.first
                                    |> Expect.equal (Ok Int)
                            ]
                            ()
        , Test.test "signature node and signature name node share the declared type (let function)" <|
            \() ->
                --     0000000001111111111
                --     1234567890123456789
                --     main : Int
                --     main =
                --         let
                --             char : Char
                --             char = 'c'
                --             ^^^^^^^^^^^ signature node (row 4, cols 9-20)
                --             ^^^^       signature name node (row 4, cols 9-13)
                --         in
                --         a
                let
                    source : String
                    source =
                        """module Main exposing (main)
main =
    let
        char : Char
        char = 'c'
    in
    char"""
                in
                case source |> buildMainModuleProject of
                    Err err ->
                        Expect.fail ("Should infer: " ++ Debug.toString err)

                    Ok ( _, proj ) ->
                        Expect.all
                            [ \_ ->
                                Elm.TypeInference.getType [ "Main" ]
                                    { start = { row = 4, column = 9 }
                                    , end = { row = 4, column = 20 }
                                    }
                                    proj
                                    |> Tuple.first
                                    |> Expect.equal (Ok Char)
                            , \_ ->
                                Elm.TypeInference.getType [ "Main" ]
                                    { start = { row = 4, column = 9 }
                                    , end = { row = 4, column = 13 }
                                    }
                                    proj
                                    |> Tuple.first
                                    |> Expect.equal (Ok Char)
                            ]
                            ()
        , Test.test "custom-type declaration nodes have no entry" <|
            \() ->
                --     000000000111111
                --     123456789012345
                --     type Box = Box
                --     ^^^^^^^^^^^^^^ declaration node (row 3, cols 1-15): misses
                case
                    """module Main exposing (main)

type Box = Box

main = 1"""
                        |> buildMainModuleProject
                of
                    Err err ->
                        Expect.fail ("Should infer: " ++ Debug.toString err)

                    Ok ( _, proj ) ->
                        Elm.TypeInference.getType [ "Main" ]
                            { start = { row = 3, column = 1 }
                            , end = { row = 3, column = 15 }
                            }
                            proj
                            |> Tuple.first
                            |> Result.mapError .details
                            |> Expect.equal (Err RangeNotFound)
        , Test.test "type-alias declaration nodes have no entry" <|
            \() ->
                --     00000000011111111112222222222
                --     12345678901234567890123456789
                --     type alias Foo = { a : Int }
                --     ^^^^^^^^^^^^^^^^^^^^^^^^^^^^ declaration node (row 3, cols 1-29): misses
                case
                    """module Main exposing (main)

type alias Foo = { a : Int }

main = 1"""
                        |> buildMainModuleProject
                of
                    Err err ->
                        Expect.fail ("Should infer: " ++ Debug.toString err)

                    Ok ( _, proj ) ->
                        Elm.TypeInference.getType [ "Main" ]
                            { start = { row = 3, column = 1 }
                            , end = { row = 3, column = 29 }
                            }
                            proj
                            |> Tuple.first
                            |> Result.mapError .details
                            |> Expect.equal (Err RangeNotFound)
        ]


expectRangeNotFound : Result InferError a -> Expect.Expectation
expectRangeNotFound result =
    case result of
        Err err ->
            Expect.equal err.details RangeNotFound

        Ok _ ->
            Expect.fail ("Expected RangeNotFound, got Ok: " ++ Debug.toString result)


isNumberLikeResult : Type -> Bool
isNumberLikeResult type_ =
    case type_ of
        Type.TypeVar name ->
            String.startsWith "number" name

        _ ->
            False


publicBoundarySuite : Test
publicBoundarySuite =
    Test.describe "Elm.TypeInference.Type.Internal.toPublicType"
        [ Test.test "an extensible record with a concrete closed tail collapses to a closed Record" <|
            \() ->
                TypeI.toPublicType ModuleIds.empty
                    { alreadyNormalized = False }
                    (TypeI.ExtensibleRecord
                        { extensionTypevar = TypeI.Record (Dict.singleton "b" TypeI.Char)
                        , fields = Dict.singleton "a" TypeI.Int
                        }
                    )
                    |> Expect.equal
                        (Type.Record { fields = Dict.fromList [ ( "a", Type.Int ), ( "b", Type.Char ) ] })
        , Test.test "a nested extensible chain flattens without losing fields" <|
            \() ->
                TypeI.toPublicType ModuleIds.empty
                    { alreadyNormalized = False }
                    (TypeI.ExtensibleRecord
                        { extensionTypevar =
                            TypeI.ExtensibleRecord
                                { extensionTypevar = TypeI.Record (Dict.singleton "c" TypeI.Bool)
                                , fields = Dict.singleton "b" TypeI.Char
                                }
                        , fields = Dict.singleton "a" TypeI.Int
                        }
                    )
                    |> Expect.equal
                        (Type.Record
                            { fields =
                                Dict.fromList
                                    [ ( "a", Type.Int )
                                    , ( "b", Type.Char )
                                    , ( "c", Type.Bool )
                                    ]
                            }
                        )
        , Test.test "an open record with a type-variable tail stays open" <|
            \() ->
                TypeI.toPublicType ModuleIds.empty
                    { alreadyNormalized = False }
                    (TypeI.ExtensibleRecord
                        { extensionTypevar = TypeI.TypeVar ( TypeVar.Generated 0, TypeVar.Normal )
                        , fields = Dict.singleton "a" TypeI.Int
                        }
                    )
                    |> Expect.equal
                        (Type.ExtensibleRecord
                            { extensionTypevar = "a"
                            , fields = Dict.singleton "a" Type.Int
                            }
                        )
        ]


testExprLeakFree : String -> Test
testExprLeakFree exprCode =
    Test.test exprCode <|
        \() ->
            case getExprTypeWithDeps [ CoreFixture.core ] exprCode of
                Err err ->
                    Expect.fail ("Has failed in a bad way: " ++ Debug.toString err)

                Ok type_ ->
                    let
                        str : String
                        str =
                            Type.toString type_
                    in
                    Expect.all
                        [ \_ -> str |> String.contains "#" |> Expect.equal False
                        , \_ -> str |> String.contains "any type" |> Expect.equal False
                        ]
                        ()


publicSurfaceLeakSuite : Test
publicSurfaceLeakSuite =
    Test.describe "published surface never leaks internal typevar details"
        ([ "\\x -> x + 1"
         , "\\x y -> x == y"
         , "[1, 2, 3]"
         , "\\r -> r.a"
         , "{ a = 1, b = 'x' }"
         , "\\x y -> (x, y)"
         , "let id x = x in (id 1, id 'a')"
         ]
            |> List.map testExprLeakFree
        )


largeInputsSuite : Test
largeInputsSuite =
    Test.describe "large inputs"
        [ Test.test "a large list literal doesn't blow the stack" <|
            \() ->
                -- One declaration's binding group holds ~2 type equations per
                -- list item; solving them used to recurse once per equation.
                ("""module Main exposing (main)

main =
    [ """
                    ++ String.join "\n    , " (List.repeat 3000 "\"a\"")
                    ++ """
    ]
"""
                )
                    |> buildMainModuleProject
                    |> Result.map (always ())
                    |> Expect.equal (Ok ())
        , Test.test "a large list of large records doesn't blow the stack" <|
            \() ->
                let
                    record : String
                    record =
                        "{ "
                            ++ (List.range 1 17
                                    |> List.map (\i -> "field" ++ String.fromInt i ++ " = " ++ String.fromInt i)
                                    |> String.join ", "
                               )
                            ++ " }"
                in
                ("""module Main exposing (main)

main =
    [ """
                    ++ String.join "\n    , " (List.repeat 500 record)
                    ++ """
    ]
"""
                )
                    |> buildMainModuleProject
                    |> Result.map (always ())
                    |> Expect.equal (Ok ())
        ]


{-| Mairson's DEXPTIME-hardness construction for ML type inference.

Each `fN` doubles its predecessor's type:
<https://dl.acm.org/doi/10.1145/96709.96748>
"Deciding ML typability is complete for deterministic exponential time"

    f0 x = ( x, x )
    f1 x = f0 (f0 x)   -- : a -> ( ( a, a ), ( a, a ) )
    f2 x = f1 (f1 x)   -- : a -> (((a,a),(a,a)),((a,a),(a,a)),...)  (16 a's)
    ...
    fN x = f(N-1) (f(N-1) x)   -- type has 4^N leaves

This lib can handle n = 4 (256 leaves) but not n = 5 (1024 leaves).
For more we'd need some structural sharing.

-}
doublingChainRegression : Test
doublingChainRegression =
    let
        doublingChainSource : Int -> String
        doublingChainSource n =
            let
                decl : Int -> String
                decl i =
                    if i == 0 then
                        """
f0 x =
    ( x, x )
"""

                    else
                        """
f{N} x =
    f{N-1} (f{N-1} x)
"""
                            |> String.replace "{N}" (String.fromInt i)
                            |> String.replace "{N-1}" (String.fromInt (i - 1))
            in
            """
module Main exposing (main)


{DECLS}

main =
    f{N}
"""
                |> String.replace "{DECLS}" (List.range 0 n |> List.map decl |> String.join "\n")
                |> String.replace "{N}" (String.fromInt n)
    in
    Test.describe "exponential blowup (self-pairing doubling chain)"
        [ Test.test "f1's inferred type is the expected doubled pair" <|
            \() ->
                getDeclType (Dict.singleton [ "Main" ] (doublingChainSource 1)) [ "Main" ] "f1"
                    |> Result.map Type.toString
                    |> Expect.equal (Ok "a -> ( ( a, a ), ( a, a ) )")
        , Test.test "doubling chain up to n = 4 (256 leaves) still infers quickly" <|
            \() ->
                doublingChainSource 4
                    |> buildMainModuleProject
                    |> Result.map (always ())
                    |> Expect.equal (Ok ())
        ]


vec2 : Type
vec2 =
    Named
        { package = "elm-explorations/linear-algebra"
        , moduleName = [ "Math", "Vector2" ]
        , name = "Vec2"
        , arguments = []
        }


vec3 : Type
vec3 =
    Named
        { package = "elm-explorations/linear-algebra"
        , moduleName = [ "Math", "Vector3" ]
        , name = "Vec3"
        , arguments = []
        }


vec4 : Type
vec4 =
    Named
        { package = "elm-explorations/linear-algebra"
        , moduleName = [ "Math", "Vector4" ]
        , name = "Vec4"
        , arguments = []
        }


mat4 : Type
mat4 =
    Named
        { package = "elm-explorations/linear-algebra"
        , moduleName = [ "Math", "Matrix4" ]
        , name = "Mat4"
        , arguments = []
        }


texture : Type
texture =
    Named
        { package = "elm-explorations/webgl"
        , moduleName = [ "WebGL", "Texture" ]
        , name = "Texture"
        , arguments = []
        }


attr : List ( String, Type ) -> ShaderFields
attr attributes =
    { attributes = attributes, uniforms = [], varyings = [] }


glslSuite : Test
glslSuite =
    Test.describe "GLSL shaders"
        [ Test.describe "storage qualifiers"
            (List.map testExpr
                [ ( "[glsl|attribute vec3 a_position;|]"
                  , isShader { attributes = [ ( "a_position", vec3 ) ], uniforms = [], varyings = [] }
                  )
                , ( "[glsl|uniform mat4 u_view;|]"
                  , isShader { attributes = [], uniforms = [ ( "u_view", mat4 ) ], varyings = [] }
                  )
                , ( "[glsl|varying vec2 v_texcoord;|]"
                  , isShader { attributes = [], uniforms = [], varyings = [ ( "v_texcoord", vec2 ) ] }
                  )
                ]
            )
        , Test.describe "variable types"
            (List.map testExpr
                [ ( "[glsl|attribute vec2 x;|]", isShader (attr [ ( "x", vec2 ) ]) )
                , ( "[glsl|attribute vec3 x;|]", isShader (attr [ ( "x", vec3 ) ]) )
                , ( "[glsl|attribute vec4 x;|]", isShader (attr [ ( "x", vec4 ) ]) )
                , ( "[glsl|attribute mat4 x;|]", isShader (attr [ ( "x", mat4 ) ]) )
                , ( "[glsl|attribute sampler2D x;|]", isShader (attr [ ( "x", texture ) ]) )
                , ( "[glsl|attribute int x;|]", isShader (attr [ ( "x", Int ) ]) )
                , ( "[glsl|attribute float x;|]", isShader (attr [ ( "x", Float ) ]) )
                , -- we drop types we don't know:
                  ( "[glsl|attribute mat3 x;|]", isShader emptyShader )
                ]
            )
        , Test.describe "whitespace and layout"
            (List.map testExpr
                [ -- do we do multiline?
                  ( """
                    [glsl|
                    attribute vec3 a_position;
                    uniform mat4 u_view;
                    varying vec2 v_texcoord;
                    |]
                    """
                  , isShader
                        { attributes = [ ( "a_position", vec3 ) ]
                        , uniforms = [ ( "u_view", mat4 ) ]
                        , varyings = [ ( "v_texcoord", vec2 ) ]
                        }
                  )
                , ( """
                    [glsl|
                        attribute vec3 x;
                    |]
                    """
                  , isShader (attr [ ( "x", vec3 ) ])
                  )
                , ( """
                    [glsl|
                    attribute
                      vec4 a_position
                         ;
                    |]
                    """
                  , isShader (attr [ ( "a_position", vec4 ) ])
                  )
                , ( """
                    [glsl|
                    attribute vec3 x;
                    void main () {
                      gl_Position = vec4(x, 1.0);
                    }
                    |]
                    """
                  , isShader (attr [ ( "x", vec3 ) ])
                  )
                ]
            )
        , Test.describe "comments"
            (List.map testExpr
                [ ( "[glsl|uniform /* hello */ mat4 u_x;|]"
                  , isShader { attributes = [], uniforms = [ ( "u_x", mat4 ) ], varyings = [] }
                  )
                , ( """
                    [glsl|
                    // a comment; with a semicolon
                    attribute vec3 x;
                    |]
                    """
                  , isShader (attr [ ( "x", vec3 ) ])
                  )
                , ( """
                    [glsl|
                    /* multi
                       line; comment */
                    attribute vec3 x;
                    |]
                    """
                  , isShader (attr [ ( "x", vec3 ) ])
                  )
                , -- decl in comment doesn't count
                  ( """
                    [glsl|
                    // attribute vec3 x;
                    |]
                    """
                  , isShader emptyShader
                  )
                ]
            )
        , Test.describe "multiple declarators"
            (List.map testExpr
                [ ( "[glsl|uniform mat4 u_x, u_y, u_z;|]"
                  , isShader
                        { attributes = []
                        , uniforms =
                            [ ( "u_x", mat4 )
                            , ( "u_y", mat4 )
                            , ( "u_z", mat4 )
                            ]
                        , varyings = []
                        }
                  )
                , ( "[glsl|uniform /* hello */ mat4 u_x, u_y, u_z;|]"
                  , isShader
                        { attributes = []
                        , uniforms =
                            [ ( "u_x", mat4 )
                            , ( "u_y", mat4 )
                            , ( "u_z", mat4 )
                            ]
                        , varyings = []
                        }
                  )
                ]
            )
        , Test.describe "precision qualifiers"
            (List.map testExpr
                [ ( "[glsl|uniform lowp float x;|]"
                  , isShader { attributes = [], uniforms = [ ( "x", Float ) ], varyings = [] }
                  )
                , ( "[glsl|attribute mediump vec3 x;|]", isShader (attr [ ( "x", vec3 ) ]) )
                , ( "[glsl|uniform highp sampler2D x;|]"
                  , isShader { attributes = [], uniforms = [ ( "x", texture ) ], varyings = [] }
                  )
                ]
            )
        , Test.describe "unknown types are dropped"
            (List.map testExpr
                [ ( "[glsl|uniform vec3 u_lights[4];|]", isShader emptyShader ) -- array
                , ( "[glsl|attribute sampler2d x;|]", isShader emptyShader ) -- lowercase spelling
                ]
            )
        , Test.describe "unification"
            (List.map testExpr
                [ ( "(\\x -> x) [glsl|attribute vec3 x;|]"
                  , isShader (attr [ ( "x", vec3 ) ])
                  )
                , -- Two shaders with the same declarations unify.
                  ( "[ [glsl|attribute vec3 x;|], [glsl|attribute vec3 x;|] ]"
                  , isList (isShader (attr [ ( "x", vec3 ) ]))
                  )
                , -- The record sets are extensible, so shaders with different
                  -- fields unify too (their sets merge).
                  ( "[ [glsl|attribute vec3 x;|], [glsl|attribute vec3 y;|] ]"
                  , isList (isShader { attributes = [ ( "x", vec3 ), ( "y", vec3 ) ], uniforms = [], varyings = [] })
                  )
                , ( "[ [glsl|attribute vec3 x;|], [glsl|attribute vec2 x;|] ]", fails )
                , ( "[ [glsl|attribute vec3 x;|], [glsl|uniform vec3 x;|] ]"
                  , isList
                        (isShader
                            { attributes = [ ( "x", vec3 ) ]
                            , uniforms = [ ( "x", vec3 ) ]
                            , varyings = []
                            }
                        )
                  )
                , ( "[ [glsl|attribute vec3 x;|], 1 ]", fails )
                , ( "[glsl|attribute vec3 x;|] 1", fails )
                ]
            )
        , Test.describe "the three sets are extensible records"
            (List.map testExpr
                [ ( "[glsl|attribute vec3 x;|]"
                  , isShader (attr [ ( "x", vec3 ) ])
                  )
                , ( "[glsl|uniform mat4 u;|]"
                  , isShader { attributes = [], uniforms = [ ( "u", mat4 ) ], varyings = [] }
                  )
                , ( "[glsl|varying vec2 v;|]"
                  , isShader { attributes = [], uniforms = [], varyings = [ ( "v", vec2 ) ] }
                  )
                , ( """
                    [glsl|
                    attribute vec3 position;
                    attribute vec3 coord;
                    uniform mat4 view;
                    varying vec2 vcoord;
                    |]
                    """
                  , isShader
                        { attributes = [ ( "position", vec3 ), ( "coord", vec3 ) ]
                        , uniforms = [ ( "view", mat4 ) ]
                        , varyings = [ ( "vcoord", vec2 ) ]
                        }
                  )
                ]
            )
        ]


shaderAnnotationSuite : Test
shaderAnnotationSuite =
    let
        opacityMathModule : String -> String -> Elm.Docs.Module
        opacityMathModule moduleName typeName =
            { name = moduleName
            , comment = ""
            , unions = [ { name = typeName, comment = "", args = [], tags = [] } ]
            , aliases = []
            , values = []
            , binops = []
            }

        linearAlgebra : Dependency
        linearAlgebra =
            { name = "elm-explorations/linear-algebra"
            , dependencies = []
            , modules =
                [ opacityMathModule "Math.Vector2" "Vec2"
                , opacityMathModule "Math.Vector3" "Vec3"
                , opacityMathModule "Math.Matrix4" "Mat4"
                ]
            }

        webgl : Dependency
        webgl =
            { name = "elm-explorations/webgl"
            , dependencies = [ "elm-explorations/linear-algebra" ]
            , modules =
                [ { name = "WebGL"
                  , comment = ""
                  , unions =
                        [ { name = "Shader"
                          , comment = ""
                          , args = [ "attributes", "uniforms", "varyings" ]
                          , tags = []
                          }
                        ]
                  , aliases = []
                  , values = []
                  , binops = []
                  }
                ]
            }

        inferShader : String -> Result TestError Type
        inferShader code =
            getDeclTypeWithDeps [ webgl, linearAlgebra ]
                (Dict.singleton [ "Main" ] (String.ExtraExtra.multilineInput code))
                [ "Main" ]
                "shader"

        header : String
        header =
            """
            module Main exposing (shader)

            import Math.Matrix4 exposing (Mat4)
            import Math.Vector2 exposing (Vec2)
            import Math.Vector3 exposing (Vec3)
            import WebGL exposing (Shader)
            """
    in
    Test.describe "Shader type annotations unify with GLSL literals"
        [ Test.test "an annotation listing the same fields as the literal (extensible)" <|
            \() ->
                inferShader
                    (header
                        ++ """

            shader : Shader { a | position : Vec3 } { b | view : Mat4 } { c | vcoord : Vec2 }
            shader =
                [glsl|
                    attribute vec3 position;
                    uniform mat4 view;
                    varying vec2 vcoord;
                |]
            """
                    )
                    |> Result.map Type.toString
                    |> Expect.equal
                        (Ok "Shader { a | position : Math.Vector3.Vec3 } { b | view : Math.Matrix4.Mat4 } { c | vcoord : Math.Vector2.Vec2 }")
        , Test.test "an annotation listing the same fields as the literal (closed)" <|
            \() ->
                inferShader
                    (header
                        ++ """

            shader : Shader { position : Vec3 } { view : Mat4 } { vcoord : Vec2 }
            shader =
                [glsl|
                    attribute vec3 position;
                    uniform mat4 view;
                    varying vec2 vcoord;
                |]
            """
                    )
                    |> Result.map Type.toString
                    |> Expect.equal
                        (Ok "Shader { position : Math.Vector3.Vec3 } { view : Math.Matrix4.Mat4 } { vcoord : Math.Vector2.Vec2 }")
        , Test.test "an annotation narrowing the literal's (open) sets" <|
            \() ->
                inferShader
                    (header
                        ++ """

            shader : Shader { position : Vec3 } { view : Mat4 } { vcoord : Vec2 }
            shader =
                [glsl|
                    attribute vec3 position;
                    attribute vec3 coord;
                    uniform mat4 view;
                    varying vec2 vcoord;
                |]
            """
                    )
                    |> Result.map Type.toString
                    |> Expect.equal
                        (Ok "Shader { position : Math.Vector3.Vec3 } { view : Math.Matrix4.Mat4 } { vcoord : Math.Vector2.Vec2 }")
        , Test.test "an annotation with fully open sets (type variables)" <|
            \() ->
                inferShader
                    (header
                        ++ """

            shader : Shader a b c
            shader =
                [glsl|attribute vec3 position;|]
            """
                    )
                    |> Expect.err
        , Test.test "a field-type mismatch is still reported" <|
            \() ->
                inferShader
                    (header
                        ++ """

            shader : Shader { position : Vec4 } { view : Mat4 } { vcoord : Vec2 }
            shader =
                [glsl|
                    attribute vec3 position;
                    uniform mat4 view;
                    varying vec2 vcoord;
                |]
            """
                    )
                    |> Expect.err
        , Test.test "two different closed annotations don't unify" <|
            \() ->
                inferShader
                    (header
                        ++ """

            other : Shader { other : Vec3 } {} {}
            other =
                [glsl|attribute vec3 position;|]

            shader : Shader { position : Vec3 } {} {}
            shader = other
            """
                    )
                    |> Expect.err
        , Test.test "an annotation using a type alias for attributes (Zinggi-elm-2d-game regression)" <|
            \() ->
                inferShader
                    (header
                        ++ """

            type alias Vertex =
                { position : Vec3 }

            shader : Shader Vertex { view : Mat4 } { vcoord : Vec2 }
            shader =
                [glsl|
                    attribute vec3 position;
                    uniform mat4 view;
                    varying vec2 vcoord;
                |]
            """
                    )
                    |> Result.map Type.toString
                    |> Expect.equal
                        (Ok "Shader Main.Vertex { view : Math.Matrix4.Mat4 } { vcoord : Math.Vector2.Vec2 }")
        ]


dependenciesSuite : Test
dependenciesSuite =
    let
        testWithCore : ( String, Result InferError Type -> Bool ) -> Test
        testWithCore ( exprCode, predicate ) =
            Test.test exprCode <|
                \() ->
                    case getExprTypeWithDeps [ CoreFixture.core ] exprCode of
                        Err (CouldntInfer err) ->
                            predicate (Err err)
                                |> Expect.equal True
                                |> Expect.onFail ("Has failed in a bad way: " ++ Debug.toString err)

                        Ok type_ ->
                            predicate (Ok type_)
                                |> Expect.equal True
                                |> Expect.onFail ("Has inferred a bad type: " ++ Type.toString type_)

                        Err err ->
                            Expect.fail <| "Has failed (but shouldn't): " ++ Debug.toString err
    in
    Test.describe "3rd party dependency types (using an elm/core fixture)"
        [ Test.describe "good expressions"
            (List.map testWithCore
                [ ( "if True then 1 else 2", isNumber )
                , ( "let x = 1 in x + 1.0", is Float )
                , ( "Just 1", isMaybe isNumber )
                , ( "List.map (\\x -> x + 1) [ 1, 2, 3 ]", isList isNumber )
                , ( "List.map (\\x -> x + 1.0) [ 1.0 ]", isList (is Float) )
                , ( "1 == 2", is Bool )
                , ( "1 :: [ 2 ]", isList isNumber ) -- (::) comes from the implicit `import List exposing (List, (::))`
                ]
            )
        , Test.describe "bad expressions"
            (List.map testWithCore
                [ ( "if 1 then 1 else 2", fails ) -- condition must be Bool
                , ( "True + 1", fails ) -- Bool isn't a number
                ]
            )
        , Test.test "a module name exposed by one package and shipped internally by another stays two distinct types" <|
            \() ->
                let
                    pkgA : Dependency
                    pkgA =
                        { name = "authorA/pkg-a"
                        , dependencies = []
                        , modules =
                            [ { name = "ModuleA"
                              , comment = ""
                              , unions = []
                              , aliases = []
                              , values =
                                    [ { name = "consume"
                                      , comment = ""
                                      , tipe =
                                            Elm.Type.Lambda
                                                (Elm.Type.Type "Char.Extra.Classification" [])
                                                (Elm.Type.Type "Basics.Int" [])
                                      }
                                    ]
                              , binops = []
                              }
                            ]
                        }

                    pkgB : Dependency
                    pkgB =
                        { name = "authorB/pkg-b"
                        , dependencies = []
                        , modules =
                            [ { name = "Char.Extra"
                              , comment = ""
                              , unions =
                                    [ { name = "Classification"
                                      , comment = ""
                                      , args = []
                                      , tags = [ ( "Alpha", [] ) ]
                                      }
                                    ]
                              , aliases = []
                              , values = []
                              , binops = []
                              }
                            ]
                        }

                    modules : Dict ModuleName String
                    modules =
                        Dict.singleton [ "Main" ]
                            """
module Main exposing (main)

import ModuleA
import Char.Extra

main = ModuleA.consume Char.Extra.Alpha
"""
                in
                getDeclTypeWithDeps [ pkgA, pkgB ] modules [ "Main" ] "main"
                    |> Result.map (always ())
                    |> Expect.err
        , Test.test "ambiguity between two same-named exposed modules across packages (miniBill/elm-ui-with-context's Element) is an error" <|
            \() ->
                let
                    elmUi : Dependency
                    elmUi =
                        { name = "mdgriffith/elm-ui"
                        , dependencies = []
                        , modules =
                            [ { name = "Element"
                              , comment = ""
                              , unions = [ { name = "Element", comment = "", args = [ "msg" ], tags = [] } ]
                              , aliases = []
                              , values = []
                              , binops = []
                              }
                            ]
                        }

                    styleElements : Dependency
                    styleElements =
                        { name = "mdgriffith/style-elements"
                        , dependencies = []
                        , modules =
                            [ { name = "Element"
                              , comment = ""
                              , unions = [ { name = "Element", comment = "", args = [ "msg" ], tags = [] } ]
                              , aliases = []
                              , values = []
                              , binops = []
                              }
                            ]
                        }

                    elmUiWithContext : Dependency
                    elmUiWithContext =
                        { name = "miniBill/elm-ui-with-context"
                        , dependencies = [ "mdgriffith/elm-ui", "mdgriffith/style-elements" ]
                        , modules =
                            [ { name = "Element.WithContext"
                              , comment = ""
                              , unions = []
                              , aliases = []
                              , values =
                                    [ { name = "toElement"
                                      , comment = ""
                                      , tipe =
                                            Elm.Type.Lambda
                                                (Elm.Type.Type "Element.Element" [ Elm.Type.Var "msg" ])
                                                (Elm.Type.Type "Basics.Int" [])
                                      }
                                    ]
                              , binops = []
                              }
                            ]
                        }

                    modules : Dict ModuleName String
                    modules =
                        Dict.singleton [ "Main" ]
                            """
module Main exposing (main)

main = 1
"""
                in
                case getDeclTypeWithDeps [ elmUi, styleElements, elmUiWithContext ] modules [ "Main" ] "main" of
                    Err (CouldntInit err) ->
                        case err of
                            ProjectError.AmbiguousModuleOwner { location, moduleName, possiblePackages } ->
                                Expect.all
                                    [ \_ ->
                                        location
                                            |> Expect.equal
                                                { package = "miniBill/elm-ui-with-context"
                                                , moduleName = [ "Element", "WithContext" ]
                                                , declarationName = "toElement"
                                                }
                                    , \_ -> moduleName |> Expect.equal "Element"
                                    , \_ -> possiblePackages |> Expect.equal [ "mdgriffith/elm-ui", "mdgriffith/style-elements" ]
                                    ]
                                    ()

                            otherError ->
                                Expect.fail ("Expected AmbiguousModuleOwner, got: " ++ Debug.toString otherError)

                    other ->
                        Expect.fail ("Expected AmbiguousModuleOwner, got: " ++ Debug.toString other)
        , Test.test "ambiguity between two packages both defining Element.text is an error" <|
            \() ->
                let
                    elmUi : Dependency
                    elmUi =
                        { name = "mdgriffith/elm-ui"
                        , dependencies = []
                        , modules =
                            [ { name = "Element"
                              , comment = ""
                              , unions = []
                              , aliases = []
                              , values =
                                    [ { name = "text"
                                      , comment = ""
                                      , tipe =
                                            Elm.Type.Lambda
                                                (Elm.Type.Type "String.String" [])
                                                (Elm.Type.Type "Basics.Int" [])
                                      }
                                    ]
                              , binops = []
                              }
                            ]
                        }

                    styleElements : Dependency
                    styleElements =
                        { name = "mdgriffith/style-elements"
                        , dependencies = []
                        , modules =
                            [ { name = "Element"
                              , comment = ""
                              , unions = []
                              , aliases = []
                              , values =
                                    [ { name = "text"
                                      , comment = ""
                                      , tipe =
                                            Elm.Type.Lambda
                                                (Elm.Type.Type "String.String" [])
                                                (Elm.Type.Type "Basics.Int" [])
                                      }
                                    ]
                              , binops = []
                              }
                            ]
                        }

                    modules : Dict ModuleName String
                    modules =
                        Dict.singleton [ "Main" ]
                            """
module Main exposing (main)

import Element

main = Element.text "hi"
"""
                in
                case getDeclTypeWithDeps [ elmUi, styleElements ] modules [ "Main" ] "main" of
                    Err (CouldntInfer err) ->
                        case err.details of
                            AmbiguousModuleOwner { moduleName, possiblePackages } ->
                                Expect.all
                                    [ \_ -> moduleName |> Expect.equal "Element"
                                    , \_ -> possiblePackages |> Expect.equal [ "mdgriffith/elm-ui", "mdgriffith/style-elements" ]
                                    ]
                                    ()

                            otherError ->
                                Expect.fail ("Expected AmbiguousModuleOwner, got: " ++ Debug.toString otherError)

                    other ->
                        Expect.fail ("Expected AmbiguousModuleOwner, got: " ++ Debug.toString other)
        , Test.test "ambiguity between two packages both defining an Element type is an error" <|
            \() ->
                let
                    elementUnion : Elm.Docs.Union
                    elementUnion =
                        { name = "Element"
                        , comment = ""
                        , args = [ "msg" ]
                        , tags = []
                        }

                    elmUi : Dependency
                    elmUi =
                        { name = "mdgriffith/elm-ui"
                        , dependencies = []
                        , modules =
                            [ { name = "Element"
                              , comment = ""
                              , unions = [ elementUnion ]
                              , aliases = []
                              , values = []
                              , binops = []
                              }
                            ]
                        }

                    styleElements : Dependency
                    styleElements =
                        { name = "mdgriffith/style-elements"
                        , dependencies = []
                        , modules =
                            [ { name = "Element"
                              , comment = ""
                              , unions = [ elementUnion ]
                              , aliases = []
                              , values = []
                              , binops = []
                              }
                            ]
                        }

                    modules : Dict ModuleName String
                    modules =
                        Dict.singleton [ "Main" ]
                            """
module Main exposing (main)

import Element

thing : Element.Element msg -> Int
thing _ = 1

main = 1
"""
                in
                case getDeclTypeWithDeps [ elmUi, styleElements ] modules [ "Main" ] "thing" of
                    Err (CouldntInfer err) ->
                        case err.details of
                            AmbiguousModuleOwner { moduleName, possiblePackages } ->
                                Expect.all
                                    [ \_ -> moduleName |> Expect.equal "Element"
                                    , \_ -> possiblePackages |> Expect.equal [ "mdgriffith/elm-ui", "mdgriffith/style-elements" ]
                                    ]
                                    ()

                            otherError ->
                                Expect.fail ("Expected AmbiguousModuleOwner, got: " ++ Debug.toString otherError)

                    other ->
                        Expect.fail ("Expected AmbiguousModuleOwner, got: " ++ Debug.toString other)
        , Test.test "a module exposed by both a direct dependency and a dependency-of-a-dependency isn't ambiguous (regression: gampleman/elm-visualization depends directly on elmcraft/core-extra, which exposes List.Extra; folkertdev/one-true-path-experiment -- itself only a direct dep -- separately depends on elm-community/list-extra, which *also* exposes a module named List.Extra, but that package isn't reachable/importable from our own source, exactly as with `elm make`)" <|
            \() ->
                let
                    coreExtra : Dependency
                    coreExtra =
                        { name = "elmcraft/core-extra"
                        , dependencies = []
                        , modules =
                            [ { name = "List.Extra"
                              , comment = ""
                              , unions = [ { name = "Sentinel", comment = "", args = [], tags = [ ( "Sentinel", [] ) ] } ]
                              , aliases = []
                              , values =
                                    [ { name = "last"
                                      , comment = ""
                                      , tipe = Elm.Type.Type "List.Extra.Sentinel" []
                                      }
                                    ]
                              , binops = []
                              }
                            ]
                        }

                    listExtra : Dependency
                    listExtra =
                        { name = "elm-community/list-extra"
                        , dependencies = []
                        , modules =
                            [ { name = "List.Extra"
                              , comment = ""
                              , unions = [ { name = "Sentinel", comment = "", args = [], tags = [ ( "Sentinel", [] ) ] } ]
                              , aliases = []
                              , values =
                                    [ { name = "last"
                                      , comment = ""
                                      , tipe = Elm.Type.Type "List.Extra.Sentinel" []
                                      }
                                    ]
                              , binops = []
                              }
                            ]
                        }

                    onePathExperiment : Dependency
                    onePathExperiment =
                        { name = "folkertdev/one-true-path-experiment"
                        , dependencies = [ "elm-community/list-extra" ]
                        , modules = []
                        }

                    modules : Dict ModuleName String
                    modules =
                        Dict.singleton [ "Main" ]
                            """
module Main exposing (main)

import List.Extra

main = List.Extra.last
"""
                in
                getDeclTypeWithDirectAndDeps
                    [ "elmcraft/core-extra", "folkertdev/one-true-path-experiment" ]
                    [ coreExtra, listExtra, onePathExperiment ]
                    modules
                    [ "Main" ]
                    "main"
                    |> Result.map (always ())
                    |> Expect.equal (Ok ())
        , Test.test "unreachable packages are pruned before registering deps (P1: same module in reachable and unreachable packages isn't ambiguous, and broken unreachable docs don't fail the build)" <|
            \() ->
                let
                    reachablePkg : Dependency
                    reachablePkg =
                        { name = "author/reachable"
                        , dependencies = []
                        , modules =
                            [ { name = "Shared"
                              , comment = ""
                              , unions = []
                              , aliases = []
                              , values =
                                    [ { name = "greet"
                                      , comment = ""
                                      , tipe = Elm.Type.Type "Basics.Int" []
                                      }
                                    ]
                              , binops = []
                              }
                            ]
                        }

                    unreachablePkg : Dependency
                    unreachablePkg =
                        { name = "author/unreachable"
                        , dependencies = []
                        , modules =
                            [ { name = "Shared"
                              , comment = ""
                              , unions = []
                              , aliases = []
                              , values =
                                    [ { name = "greet"
                                      , comment = ""
                                      , tipe =
                                            -- 4-tuples are impossible in docs.json;
                                            -- registering this package must fail,
                                            -- so reaching `Ok` proves it was pruned.
                                            Elm.Type.Tuple
                                                [ Elm.Type.Type "Basics.Int" []
                                                , Elm.Type.Type "Basics.Int" []
                                                , Elm.Type.Type "Basics.Int" []
                                                , Elm.Type.Type "Basics.Int" []
                                                ]
                                      }
                                    ]
                              , binops = []
                              }
                            ]
                        }

                    modules : Dict ModuleName String
                    modules =
                        Dict.singleton [ "Main" ]
                            """
module Main exposing (main)

import Shared

main = Shared.greet
"""
                in
                getDeclTypeWithDirectAndDeps
                    [ "author/reachable" ]
                    [ reachablePkg, unreachablePkg ]
                    modules
                    [ "Main" ]
                    "main"
                    |> Result.map (always ())
                    |> Expect.equal (Ok ())
        , Test.test "`import Platform.Cmd as Cmd exposing (Cmd)` is implicit" <|
            \() ->
                let
                    modules : Dict ModuleName String
                    modules =
                        Dict.singleton [ "Main" ]
                            """
module Main exposing (main)

main : Cmd msg
main = Cmd.none
"""
                in
                getDeclTypeWithDeps [ CoreFixture.core ] modules [ "Main" ] "main"
                    |> Result.map Type.toString
                    |> Expect.equal (Ok "Platform.Cmd.Cmd msg")
        , Test.test "custom operator" <|
            \() ->
                let
                    pkgCustomOps : Dependency
                    pkgCustomOps =
                        { name = "author/custom-ops"
                        , dependencies = [ "elm/core" ]
                        , modules =
                            [ { name = "CustomOps"
                              , comment = ""
                              , unions = []
                              , aliases = []
                              , values = []
                              , binops =
                                    [ { name = "|="
                                      , comment = ""
                                      , tipe =
                                            Elm.Type.Lambda
                                                (Elm.Type.Type "Basics.Int" [])
                                                (Elm.Type.Lambda
                                                    (Elm.Type.Type "Basics.Int" [])
                                                    (Elm.Type.Type "Basics.Int" [])
                                                )
                                      , associativity = Elm.Docs.Left
                                      , precedence = 5
                                      }
                                    ]
                              }
                            ]
                        }

                    modules : Dict ModuleName String
                    modules =
                        Dict.singleton [ "Main" ]
                            """
module Main exposing (main)

import CustomOps exposing ((|=))

main = 1 |= 2
"""
                in
                getDeclTypeWithDeps [ CoreFixture.core, pkgCustomOps ] modules [ "Main" ] "main"
                    |> Result.map (Ok >> is Int)
                    |> Expect.equal (Ok True)
        , Test.test "`Basics.Bool` unifies with `True` (qualified primitive)" <|
            \() ->
                let
                    modules : Dict ModuleName String
                    modules =
                        Dict.singleton [ "Main" ]
                            """
module Main exposing (x)

x : Basics.Bool
x = True
"""
                in
                getDeclTypeWithDeps [ CoreFixture.core ] modules [ "Main" ] "x"
                    |> Result.map (Ok >> is Bool)
                    |> Expect.equal (Ok True)
        , Test.test "`x : B.Int` (aliased import) unifies with an Int literal" <|
            \() ->
                let
                    modules : Dict ModuleName String
                    modules =
                        Dict.singleton [ "Main" ]
                            """
module Main exposing (x)

import Basics as B

x : B.Int
x = 1
"""
                in
                getDeclTypeWithDeps [ CoreFixture.core ] modules [ "Main" ] "x"
                    |> Result.map (Ok >> is Int)
                    |> Expect.equal (Ok True)
        , Test.test "`x : Char.Char` unifies with a Char literal" <|
            \() ->
                let
                    modules : Dict ModuleName String
                    modules =
                        Dict.singleton [ "Main" ]
                            """
module Main exposing (x)

x : Char.Char
x = 'a'
"""
                in
                getDeclTypeWithDeps [ CoreFixture.core ] modules [ "Main" ] "x"
                    |> Result.map (Ok >> is Char)
                    |> Expect.equal (Ok True)
        ]


bindingGroupSuite : Test
bindingGroupSuite =
    Test.describe "binding groups"
        [ Test.test "top-level declaration order doesn't matter" <|
            \() ->
                let
                    modules : Dict ModuleName String
                    modules =
                        Dict.singleton [ "Main" ]
                            """
module Main exposing (main)

main = helper 1
helper x = x
"""
                in
                getDeclType modules [ "Main" ] "main"
                    |> Result.map Type.toString
                    |> Expect.equal (Ok "number")
        , Test.test "mutual recursion between two top-level declarations" <|
            \() ->
                let
                    modules : Dict ModuleName String
                    modules =
                        Dict.singleton [ "Main" ]
                            """
module Main exposing (main)

isEven n = if n == 0 then True else isOdd n
isOdd n = if n == 0 then False else isEven n
main = isEven
"""
                in
                getDeclTypeWithDeps [ CoreFixture.core ] modules [ "Main" ] "main"
                    |> Result.map Type.toString
                    |> Expect.equal (Ok "number -> Bool")
        , Test.test "a top-level var is usable, at its own inferred type, across modules" <|
            \() ->
                let
                    modules : Dict ModuleName String
                    modules =
                        Dict.fromList
                            [ ( [ "Other" ]
                              , """
module Other exposing (identity)

identity x = x
"""
                              )
                            , ( [ "Main" ]
                              , """
module Main exposing (main)

import Other

main = Other.identity 1
"""
                              )
                            ]
                in
                getDeclType modules [ "Main" ] "main"
                    |> Result.map (Ok >> isNumber)
                    |> Expect.equal (Ok True)
        , Test.test "a project's own custom-type constructor is usable in an expression" <|
            \() ->
                let
                    modules : Dict ModuleName String
                    modules =
                        Dict.singleton [ "Main" ]
                            """
module Main exposing (main)

type Box a = Box a
main = Box 1
"""
                in
                getDeclType modules [ "Main" ] "main"
                    |> Result.map Type.toString
                    |> Expect.equal (Ok "Main.Box number")
        , Test.test "a custom operator declaration is type-checked (infix usage)" <|
            \() ->
                let
                    modules : Dict ModuleName String
                    modules =
                        Dict.singleton [ "Main" ]
                            """
module Main exposing (main)

myAdd a b = a

infix left 6 (+) = myAdd

main = 1 + 2
"""
                in
                getDeclType modules [ "Main" ] "main"
                    |> Result.map (Ok >> isNumber)
                    |> Expect.equal (Ok True)
        , Test.test "a custom operator declaration is type-checked (prefix usage)" <|
            \() ->
                let
                    modules : Dict ModuleName String
                    modules =
                        Dict.singleton [ "Main" ]
                            """
module Main exposing (main)

myAdd a b = a

infix left 6 (+) = myAdd

main = (+) 1 2
"""
                in
                getDeclType modules [ "Main" ] "main"
                    |> Result.map (Ok >> isNumber)
                    |> Expect.equal (Ok True)
        , Test.test "a custom operator declaration aliasing an imported function is type-checked" <|
            \() ->
                let
                    modules : Dict ModuleName String
                    modules =
                        Dict.fromList
                            [ ( [ "Other" ]
                              , """
module Other exposing (myAdd)

myAdd a b = a
"""
                              )
                            , ( [ "Main" ]
                              , """
module Main exposing (main)

import Other exposing (myAdd)

infix left 6 (+) = myAdd

main = 1 + 2
"""
                              )
                            ]
                in
                getDeclType modules [ "Main" ] "main"
                    |> Result.map (Ok >> isNumber)
                    |> Expect.equal (Ok True)
        , Test.test "a let destructuring can use a let function defined above it" <|
            \() ->
                let
                    modules : Dict ModuleName String
                    modules =
                        Dict.singleton [ "Main" ]
                            """
module Main exposing (main)

main =
    let
        pair = ( 1, 'a' )
        ( n, c ) = pair
    in
    c
"""
                in
                getDeclType modules [ "Main" ] "main"
                    |> Result.map Type.toString
                    |> Expect.equal (Ok "Char")
        , Test.test "a let destructuring can use a let function defined below it" <|
            \() ->
                let
                    modules : Dict ModuleName String
                    modules =
                        Dict.singleton [ "Main" ]
                            """
module Main exposing (main)

main =
    let
        ( n, c ) = pair
        pair = ( 1, 'a' )
    in
    c
"""
                in
                getDeclType modules [ "Main" ] "main"
                    |> Result.map Type.toString
                    |> Expect.equal (Ok "Char")
        , Test.test "a let function can use a name bound by a let destructuring below it" <|
            \() ->
                let
                    modules : Dict ModuleName String
                    modules =
                        Dict.singleton [ "Main" ]
                            """
module Main exposing (main)

main =
    let
        useIt = c
        ( n, c ) = ( 1, 'a' )
    in
    useIt
"""
                in
                getDeclType modules [ "Main" ] "main"
                    |> Result.map Type.toString
                    |> Expect.equal (Ok "Char")
        , Test.test "a let record destructuring can use a let function defined above it" <|
            \() ->
                let
                    modules : Dict ModuleName String
                    modules =
                        Dict.singleton [ "Main" ]
                            """
module Main exposing (main)

main =
    let
        record : { a : Char, b : Int }
        record = { a = 'x', b = 1 }

        { a, b } = record
    in
    a
"""
                in
                getDeclType modules [ "Main" ] "main"
                    |> Result.map Type.toString
                    |> Expect.equal (Ok "Char")
        , Test.test "a chain of let destructurings resolves in dependency order" <|
            \() ->
                let
                    modules : Dict ModuleName String
                    modules =
                        Dict.singleton [ "Main" ]
                            """
module Main exposing (main)

main =
    let
        ( c, d ) = ( b, 'y' )
        ( a, b ) = start
        start = ( 'x', 'z' )
    in
    c
"""
                in
                getDeclType modules [ "Main" ] "main"
                    |> Result.map Type.toString
                    |> Expect.equal (Ok "Char")
        , Test.test "a case-pattern variable shadows an implicitly imported name" <|
            \() ->
                let
                    modules : Dict ModuleName String
                    modules =
                        Dict.singleton [ "Main" ]
                            """
module Main exposing (main)

type Box a = Box a

main =
    case Box 'x' of
        Box identity ->
            identity
"""
                in
                getDeclTypeWithDeps [ CoreFixture.core ] modules [ "Main" ] "main"
                    |> Result.map Type.toString
                    |> Expect.equal (Ok "Char")
        , Test.test "a let binding shadows an implicitly imported name" <|
            \() ->
                let
                    modules : Dict ModuleName String
                    modules =
                        Dict.singleton [ "Main" ]
                            """
module Main exposing (main)

main =
    let
        identity = 'x'
    in
    identity
"""
                in
                getDeclTypeWithDeps [ CoreFixture.core ] modules [ "Main" ] "main"
                    |> Result.map Type.toString
                    |> Expect.equal (Ok "Char")
        , Test.test "a lambda argument shadows an implicitly imported name" <|
            \() ->
                let
                    modules : Dict ModuleName String
                    modules =
                        Dict.singleton [ "Main" ]
                            """
module Main exposing (main)

main =
    (\\identity -> identity) 'x'
"""
                in
                getDeclTypeWithDeps [ CoreFixture.core ] modules [ "Main" ] "main"
                    |> Result.map Type.toString
                    |> Expect.equal (Ok "Char")
        , Test.test "a function argument shadows an implicitly imported name" <|
            \() ->
                let
                    modules : Dict ModuleName String
                    modules =
                        Dict.singleton [ "Main" ]
                            """
module Main exposing (main)

useIt identity = identity

main = useIt 'x'
"""
                in
                getDeclTypeWithDeps [ CoreFixture.core ] modules [ "Main" ] "main"
                    |> Result.map Type.toString
                    |> Expect.equal (Ok "Char")
        , Test.test "a local binding shadowing an implicitly imported name keeps the annotated type of its declaration" <|
            \() ->
                let
                    modules : Dict ModuleName String
                    modules =
                        Dict.singleton [ "Main" ]
                            """
module Main exposing (main)

type MyResult e a = MyOk a | MyErr e

main : MyResult Char Int
main =
    let
        change = MyErr 'x'
    in
    case change of
        MyOk c -> MyOk c
        MyErr e -> MyErr e
"""
                in
                getDeclTypeWithDeps [ CoreFixture.core ] modules [ "Main" ] "main"
                    |> Result.map Type.toString
                    |> Expect.equal (Ok "Main.MyResult Char Int")
        , Test.test "a qualifier shared by an alias and a real module resolves a type to whichever declares it" <|
            \() ->
                let
                    modules : Dict ModuleName String
                    modules =
                        Dict.fromList
                            [ ( [ "Parser" ]
                              , """
module Parser exposing (Problem(..))

type Problem = Oops
"""
                              )
                            , ( [ "Elm", "Parser" ]
                              , """
module Elm.Parser exposing (parse)

parse x = x
"""
                              )
                            , ( [ "Main" ]
                              , """
module Main exposing (main)

import Elm.Parser as Parser
import Parser

describe : Parser.Problem -> Char
describe problem = 'x'

main = describe Parser.Oops
"""
                              )
                            ]
                in
                getDeclType modules [ "Main" ] "main"
                    |> Result.map Type.toString
                    |> Expect.equal (Ok "Char")
        , Test.test "a qualifier shared by an alias and a real module prefers the aliased module when it declares the type" <|
            \() ->
                let
                    modules : Dict ModuleName String
                    modules =
                        Dict.fromList
                            [ ( [ "Parser" ]
                              , """
module Parser exposing (Problem(..))

type Problem = TheWrongOne
"""
                              )
                            , ( [ "Elm", "Parser" ]
                              , """
module Elm.Parser exposing (Problem(..))

type Problem = TheRightOne
"""
                              )
                            , ( [ "Main" ]
                              , """
module Main exposing (main)

import Elm.Parser as Parser
import Parser

main : Parser.Problem
main = Parser.TheRightOne
"""
                              )
                            ]
                in
                getDeclType modules [ "Main" ] "main"
                    |> Result.map Type.toString
                    |> Expect.equal (Ok "Elm.Parser.Problem")
        , Test.test "an aliased qualifier still resolves when no module of the alias's own name is imported" <|
            \() ->
                let
                    modules : Dict ModuleName String
                    modules =
                        Dict.fromList
                            [ ( [ "Elm", "Parser" ]
                              , """
module Elm.Parser exposing (Problem(..))

type Problem = Oops
"""
                              )
                            , ( [ "Main" ]
                              , """
module Main exposing (main)

import Elm.Parser as Parser

main : Parser.Problem
main = Parser.Oops
"""
                              )
                            ]
                in
                getDeclType modules [ "Main" ] "main"
                    |> Result.map Type.toString
                    |> Expect.equal (Ok "Elm.Parser.Problem")
        , Test.test "an `as` destructuring binds both the alias and the inner names" <|
            \() ->
                let
                    modules : Dict ModuleName String
                    modules =
                        Dict.singleton [ "Main" ]
                            """
module Main exposing (main)

main =
    let
        useAlias = whole
        ({ a } as whole) = record
        record : { a : Char }
        record = { a = 'x' }
    in
    ( useAlias, a )
"""
                in
                getDeclType modules [ "Main" ] "main"
                    |> Result.map Type.toString
                    |> Expect.equal (Ok "( { a : Char }, Char )")
        , Test.test "an annotated let function breaks the cycle so a polymorphic helper generalizes (tron-gui changeLabel regression)" <|
            \() ->
                let
                    modules : Dict ModuleName String
                    modules =
                        Dict.singleton [ "Main" ]
                            """
module Main exposing (main)

type T
    = A Int
    | B String

main =
    let
        -- must be unannotated
        f x =
            let
                _ =
                    g (A 0)
            in
            x

        g : T -> T
        g t =
            case t of
                A n ->
                    A (f n)

                B s ->
                    B (f s)
    in
    g
"""
                in
                getDeclType modules [ "Main" ] "main"
                    |> Result.map (always ())
                    |> Expect.equal (Ok ())
        , Test.test "let record destructuring generalizes each binding separately (jeongoon/elmnt-scrollpicker regression)" <|
            \() ->
                let
                    modules : Dict ModuleName String
                    modules =
                        Dict.singleton [ "Main" ]
                            """
module Main exposing (main)

type alias LengthOrAuto c =
    { c | value : String, lengthOrAuto : () }

type alias Overflow c =
    { c | value : String, overflow : () }

mk :
    Int
    ->
        { w : LengthOrAuto c -> String
        , o : Overflow c -> String
        }
mk b =
    { w = \\_ -> "w"
    , o = \\_ -> "o"
    }

main =
    let
        { w, o } =
            mk 1
    in
    ( w
        { value = "x"
        , lengthOrAuto = ()
        , extraLength = ()
        }
    , o
        { value = "y"
        , overflow = ()
        , extraOverflow = ()
        }
    )
"""
                in
                getDeclType modules [ "Main" ] "main"
                    |> Result.map (always ())
                    |> Expect.equal (Ok ())
        ]


mainModule : FullModuleName
mainModule =
    FullModuleName.fromModuleName_ [ "Main" ]


testModuleMapping : ModuleIds.Mapping
testModuleMapping =
    ModuleIds.intern mainModule ModuleIds.empty
        |> Tuple.second


mainModuleId : ModuleId
mainModuleId =
    ModuleIds.getId mainModule testModuleMapping
        |> Maybe.withDefault -1


generatedVar : Int -> MonoType
generatedVar n =
    TypeI.TypeVar ( TypeVar.Generated n, TypeVar.Normal )


runUnify : Dict ( ModuleId, PackageName, String ) TypeAlias -> List ( MonoType, MonoType ) -> Result InferError SubstitutionMap.SubstitutionMap
runUnify typeAliases eqs =
    (State.do
        (Unify.unifyMany
            { typeAliases = typeAliases
            , moduleName = mainModule
            , declarationNames = []
            , moduleMapping = testModuleMapping
            }
            eqs
        )
     <|
        \() ->
            State.getSubst
    )
        |> State.run
            (State.test_initFull
                { lexicalEnv = Dict.empty
                , globalEnv = Dict.empty
                }
            )
        |> Tuple.first


{-| Temporary suite before we refactor/fix `Type.fromTypeAnnotation`'s
unqualified-name resolution bug.
-}
unifyAliasSuite : Test
unifyAliasSuite =
    let
        pairAlias : Unify.TypeAlias
        pairAlias =
            { args = [ ( TypeVar.Named "a", TypeVar.Normal ) ]
            , type_ =
                TypeI.Tuple2
                    (TypeI.TypeVar ( TypeVar.Named "a", TypeVar.Normal ))
                    (TypeI.TypeVar ( TypeVar.Named "a", TypeVar.Normal ))
            }

        typeAliases : Dict ( ModuleId, PackageName, String ) TypeAlias
        typeAliases =
            Dict.singleton ( mainModuleId, "", "Pair" ) pairAlias

        pairOf : MonoType -> MonoType
        pairOf t =
            TypeI.UserDefinedType
                { package = ""
                , moduleId = mainModuleId
                , name = "Pair"
                , args = [ t ]
                }

        run : List ( MonoType, MonoType ) -> Result InferError SubstitutionMap.SubstitutionMap
        run =
            runUnify typeAliases
    in
    Test.describe "Unify: type alias expansion"
        [ Test.test "a Pair Float unifies with (Float, Float)" <|
            \() ->
                run
                    [ ( pairOf TypeI.Float
                      , TypeI.Tuple2 (generatedVar 0) (generatedVar 1)
                      )
                    ]
                    |> Result.map
                        (\subst ->
                            let
                                ( res, _, _ ) =
                                    SubstitutionMap.substituteMono
                                        subst
                                        (TypeI.Tuple2 (generatedVar 0) (generatedVar 1))
                            in
                            res
                        )
                    |> Expect.equal (Ok (TypeI.Tuple2 TypeI.Float TypeI.Float))
        , Test.test "two different uses of the same alias don't leak into each other" <|
            \() ->
                run
                    [ ( pairOf TypeI.Float
                      , TypeI.Tuple2 (generatedVar 0) (generatedVar 1)
                      )
                    , ( pairOf TypeI.Char
                      , TypeI.Tuple2 (generatedVar 2) (generatedVar 3)
                      )
                    ]
                    |> Result.map
                        (\subst ->
                            let
                                ( res0, _, _ ) =
                                    SubstitutionMap.substituteMono subst (generatedVar 0)

                                ( res2, _, _ ) =
                                    SubstitutionMap.substituteMono subst (generatedVar 2)
                            in
                            ( res0, res2 )
                        )
                    |> Expect.equal (Ok ( TypeI.Float, TypeI.Char ))
        , Test.test "a Pair Float does not unify with (Float, Char)" <|
            \() ->
                run
                    [ ( pairOf TypeI.Float
                      , TypeI.Tuple2 TypeI.Float TypeI.Char
                      )
                    ]
                    |> Result.map (always ())
                    |> Expect.err
        ]


aliasPreservedInInferredTypesSuite : Test
aliasPreservedInInferredTypesSuite =
    let
        declType : String -> String -> Result TestError String
        declType code name =
            getDeclType
                (Dict.singleton [ "Main" ] (String.ExtraExtra.multilineInput code))
                [ "Main" ]
                name
                |> Result.map Type.toString
    in
    Test.describe "Inferred types keep annotated type aliases"
        [ Test.test "`foo : X` is reported as `X`, not as the record" <|
            \() ->
                declType
                    """
            module Main exposing (foo)

            type alias X =
                { a : Int
                , b : String
                }

            foo : X
            foo = { a = 5, b = "hello" }
            """
                    "foo"
                    |> Expect.equal (Ok "Main.X")
        , Test.test "an annotation spelling out the record is reported as the record" <|
            \() ->
                declType
                    """
            module Main exposing (bar)

            type alias X =
                { a : Int
                , b : String
                }

            bar : { a : Int, b : String }
            bar = { a = 10, b = "world" }
            """
                    "bar"
                    |> Expect.equal (Ok "{ a : Int, b : String }")
        , Test.test "an alias with arguments keeps its arguments" <|
            \() ->
                declType
                    """
            module Main exposing (p)

            type alias Pair a =
                ( a, a )

            p : Pair Int
            p = ( 1, 2 )
            """
                    "p"
                    |> Expect.equal (Ok "Main.Pair Int")
        , Test.test "an alias that is just its type variable doesn't cause an infinite type (Orasund-elm-cellautomata regression)" <|
            \() ->
                declType
                    """
            module Main exposing (f)

            type alias Id a =
                a

            f : Id a -> Id a
            f x = x
            """
                    "f"
                    |> Expect.equal (Ok "Main.Id a -> Main.Id a")
        , Test.test "`[ foo, bar ]` binds the element type to the alias first, so it keeps `X` (like the Elm compiler)" <|
            \() ->
                declType
                    """
            module Main exposing (main)

            type alias X =
                { a : Int
                , b : String
                }

            foo : X
            foo = { a = 5, b = "hello" }

            bar : { a : Int, b : String }
            bar = { a = 10, b = "world" }

            main = [ foo, bar ]
            """
                    "main"
                    |> Expect.equal (Ok "List Main.X")
        , Test.test "`[ foo, foo ]` agrees on the alias, so it keeps `X`" <|
            \() ->
                declType
                    """
            module Main exposing (main)

            type alias X =
                { a : Int
                , b : String
                }

            foo : X
            foo = { a = 5, b = "hello" }

            bar : { a : Int, b : String }
            bar = { a = 10, b = "world" }

            main = [ foo, foo ]
            """
                    "main"
                    |> Expect.equal (Ok "List Main.X")
        , Test.test "`[ bar, foo ]` binds the element type to the record first, so it keeps the record" <|
            \() ->
                declType
                    """
            module Main exposing (main)

            type alias X =
                { a : Int
                , b : String
                }

            foo : X
            foo = { a = 5, b = "hello" }

            bar : { a : Int, b : String }
            bar = { a = 10, b = "world" }

            main = [ bar, foo ]
            """
                    "main"
                    |> Expect.equal (Ok "List { a : Int, b : String }")
        , Test.test "first binding wins at any depth: `[ [ foo ], [ bar ] ]` keeps `X`" <|
            \() ->
                declType
                    """
            module Main exposing (main)

            type alias X =
                { a : Int
                , b : String
                }

            foo : X
            foo = { a = 5, b = "hello" }

            bar : { a : Int, b : String }
            bar = { a = 10, b = "world" }

            main = [ [ foo ], [ bar ] ]
            """
                    "main"
                    |> Expect.equal (Ok "List (List Main.X)")
        , Test.test "the same alias with different arguments unifies its arguments" <|
            \() ->
                declType
                    """
            module Main exposing (main)

            type alias Pair a =
                ( a, a )

            pf : a -> Pair a
            pf a = ( a, a )

            main = [ pf 1, pf 2.5 ]
            """
                    "main"
                    |> Expect.equal (Ok "List (Main.Pair Float)")
        , Test.test "`[ bar, bar ]` agrees on the record" <|
            \() ->
                declType
                    """
            module Main exposing (main)

            type alias X =
                { a : Int
                , b : String
                }

            foo : X
            foo = { a = 5, b = "hello" }

            bar : { a : Int, b : String }
            bar = { a = 10, b = "world" }

            main = [ bar, bar ]
            """
                    "main"
                    |> Expect.equal (Ok "List { a : Int, b : String }")
        ]


expandSuite : Test
expandSuite =
    let
        named : ModuleName -> String -> List Type -> Type
        named moduleName name arguments =
            Named
                { package = ""
                , moduleName = moduleName
                , name = name
                , arguments = arguments
                }

        record : List ( String, Type ) -> Type
        record fields =
            Record { fields = Dict.fromList fields }

        expandInMain : String -> Type -> Result TestError Type
        expandInMain code type_ =
            buildMainModuleProject (String.ExtraExtra.multilineInput code)
                |> Result.map (\( _, proj ) -> Elm.TypeInference.expand proj type_)

        expandedDecl : Dict ModuleName String -> ModuleName -> Result TestError ( Type, Type )
        expandedDecl modules moduleName =
            getDeclTypeAndProject Nothing [] [] (Dict.map (\_ -> String.ExtraExtra.multilineInput) modules) moduleName "x"
                |> Result.map (\( t, proj ) -> ( t, Elm.TypeInference.expand proj t ))

        header : String
        header =
            """
            module Main exposing (x)

            type alias X =
                { a : Int
                , b : String
                }

            type alias Pair a =
                ( a, a )

            type alias Wrapper =
                { inner : X
                , pairs : List (Pair Int)
                }

            type alias HasA r =
                { r | a : Int }

            type Custom
                = Custom X

            x = 1
            """

        run : Type -> Result TestError Type
        run =
            expandInMain header
    in
    Test.describe "Elm.TypeInference.expand"
        [ Test.test "an alias becomes the record underneath" <|
            \() ->
                run (named [ "Main" ] "X" [])
                    |> Expect.equal (Ok (record [ ( "a", Int ), ( "b", String ) ]))
        , Test.test "alias arguments are substituted" <|
            \() ->
                run (named [ "Main" ] "Pair" [ Float ])
                    |> Expect.equal (Ok (Tuple2 Float Float))
        , Test.test "aliases are expanded inside other types" <|
            \() ->
                run (Function { from = List (named [ "Main" ] "X" []), to = Tuple2 (named [ "Main" ] "Pair" [ Int ]) Bool })
                    |> Expect.equal
                        (Ok
                            (Function
                                { from = List (record [ ( "a", Int ), ( "b", String ) ])
                                , to = Tuple2 (Tuple2 Int Int) Bool
                                }
                            )
                        )
        , Test.test "aliases within the expansion of an alias are expanded too" <|
            \() ->
                run (named [ "Main" ] "Wrapper" [])
                    |> Expect.equal
                        (Ok
                            (record
                                [ ( "inner", record [ ( "a", Int ), ( "b", String ) ] )
                                , ( "pairs", List (Tuple2 Int Int) )
                                ]
                            )
                        )
        , Test.test "aliases are expanded within the arguments of a custom type, which itself stays" <|
            \() ->
                run (named [ "Main" ] "Custom" [ named [ "Main" ] "X" [] ])
                    |> Expect.equal
                        (Ok (named [ "Main" ] "Custom" [ record [ ( "a", Int ), ( "b", String ) ] ]))
        , Test.test "an extensible alias applied to a type variable stays extensible" <|
            \() ->
                run (named [ "Main" ] "HasA" [ TypeVar "r" ])
                    |> Expect.equal
                        (Ok (ExtensibleRecord { fields = Dict.fromList [ ( "a", Int ) ], extensionTypevar = "r" }))
        , Test.test "an extensible alias applied to a record is a plain record" <|
            \() ->
                run (named [ "Main" ] "HasA" [ record [ ( "b", String ) ] ])
                    |> Expect.equal (Ok (record [ ( "a", Int ), ( "b", String ) ]))
        , Test.test "a type without aliases is left alone" <|
            \() ->
                run (Function { from = TypeVar "a", to = List (Tuple2 Int (TypeVar "number")) })
                    |> Expect.equal (Ok (Function { from = TypeVar "a", to = List (Tuple2 Int (TypeVar "number")) }))
        , Test.test "an alias given the wrong number of arguments is left alone" <|
            \() ->
                run (named [ "Main" ] "Pair" [])
                    |> Expect.equal (Ok (named [ "Main" ] "Pair" []))
        , Test.test "an unknown type is left alone" <|
            \() ->
                run (named [ "Main" ] "Nonexistent" [])
                    |> Expect.equal (Ok (named [ "Main" ] "Nonexistent" []))
        , Test.test "a type from a module the project doesn't know is left alone" <|
            \() ->
                run (named [ "Nope" ] "X" [])
                    |> Expect.equal (Ok (named [ "Nope" ] "X" []))
        , Test.test "expanding the inferred type of a `foo : X` declaration" <|
            \() ->
                expandedDecl
                    (Dict.singleton [ "Main" ]
                        """
        module Main exposing (x)

        type alias X =
            { a : Int }

        x : X
        x = { a = 1 }
        """
                    )
                    [ "Main" ]
                    |> Expect.equal
                        (Ok
                            ( named [ "Main" ] "X" []
                            , record [ ( "a", Int ) ]
                            )
                        )
        , Test.test "aliases of other (not yet inferred) project modules are found" <|
            \() ->
                expandedDecl
                    (Dict.fromList
                        [ ( [ "Main" ]
                          , """
            module Main exposing (x)

            import Types exposing (Point)

            x : Point
            x = { px = 1, py = 2 }
            """
                          )
                        , ( [ "Types" ]
                          , """
            module Types exposing (Point)

            type alias Point =
                { px : Int, py : Int }
            """
                          )
                        ]
                    )
                    [ "Main" ]
                    |> Expect.equal
                        (Ok
                            ( named [ "Types" ] "Point" []
                            , record [ ( "px", Int ), ( "py", Int ) ]
                            )
                        )
        , Test.test "an alias to a Shader slot is expanded in the Shader" <|
            \() ->
                expandInMain header
                    (WebGLShader
                        { attributes = record []
                        , uniforms = record [ ( "u", named [ "Main" ] "Pair" [ Int ] ) ]
                        , varyings = TypeVar "v"
                        }
                    )
                    |> Expect.equal
                        (Ok
                            (WebGLShader
                                { attributes = record []
                                , uniforms = record [ ( "u", Tuple2 Int Int ) ]
                                , varyings = TypeVar "v"
                                }
                            )
                        )
        ]


{-| Nested extensible-record aliases should be fully expanded for clarity.

Found in `y047aka/elm-reset-css`.

-}
nestedExtensibleAliasRegression : Test
nestedExtensibleAliasRegression =
    let
        dep : Dependency
        dep =
            { name = "pkg/dep"
            , dependencies = [ "elm/core" ]
            , modules =
                [ { name = "M"
                  , comment = ""
                  , unions = []
                  , aliases =
                        [ { name = "Outer"
                          , comment = ""
                          , args = [ "c" ]
                          , tipe = Elm.Type.Record [ ( "outer", Elm.Type.Type "Basics.Int" [] ) ] (Just "c")
                          }
                        , { name = "Inner"
                          , comment = ""
                          , args = []
                          , tipe = Elm.Type.Record [ ( "inner", Elm.Type.Type "Basics.Int" [] ) ] Nothing
                          }
                        ]
                  , values =
                        [ { name = "make"
                          , comment = ""
                          , tipe = Elm.Type.Type "M.Outer" [ Elm.Type.Type "M.Inner" [] ]
                          }
                        , { name = "takeInt"
                          , comment = ""
                          , tipe = Elm.Type.Lambda (Elm.Type.Type "Basics.Int" []) (Elm.Type.Type "Basics.Int" [])
                          }
                        ]
                  , binops = []
                  }
                ]
            }

        modules : Dict ModuleName String
        modules =
            Dict.singleton [ "Main" ]
                (String.ExtraExtra.multilineInput """
                module Main exposing (main)

                import M

                main = M.takeInt M.make
                """)
    in
    Test.test "a nested extensible alias mismatch reports real fields, not <bug> placeholder" <|
        \() ->
            case getDeclTypeWithDeps [ dep, CoreFixture.core ] modules [ "Main" ] "main" of
                Ok _ ->
                    Expect.fail "should have failed (Int != record)"

                Err err ->
                    Debug.toString err
                        |> String.contains "non-var as extensible"
                        |> Expect.equal False
                        |> Expect.onFail ("error still contains <bug> placeholder: " ++ Debug.toString err)


{-| `elm-review-unused` regression: `comparable` check must expand aliases inside a structural type
-}
comparableAliasedTupleRegression : Test
comparableAliasedTupleRegression =
    let
        moduleNameAlias : Unify.TypeAlias
        moduleNameAlias =
            { args = []
            , type_ = TypeI.List TypeI.String
            }

        typeAliases : Dict ( ModuleId, PackageName, String ) TypeAlias
        typeAliases =
            Dict.singleton ( mainModuleId, "", "ModuleName" ) moduleNameAlias

        moduleNameType : MonoType
        moduleNameType =
            TypeI.UserDefinedType
                { package = ""
                , moduleId = mainModuleId
                , name = "ModuleName"
                , args = []
                }

        comparableVar : MonoType
        comparableVar =
            TypeI.TypeVar ( TypeVar.Generated 0, TypeVar.Comparable )
    in
    Test.test "a Tuple2 with an aliased (List String) element unifies with a `comparable` var" <|
        \() ->
            runUnify typeAliases
                [ ( comparableVar
                  , TypeI.Tuple2 moduleNameType TypeI.String
                  )
                ]
                |> Result.map (always ())
                |> Expect.equal (Ok ())


{-| `optimizations-plan.md` Step 1: path compression must not jump _over_ a
quantified var. `SubstitutionMap.substitute` removes the scheme's bound ids
from the map's domain before substituting the body, precisely so a chain
resolution stops there instead of continuing on to whatever the bound var
would otherwise point at outside the map. This assumes a quantified var is
never itself in the substitution's domain (see `optimizations-plan.md` Step 1
"One invariant to verify, not assume") -- this test pins that behavior down.
-}
substitutionMapCompressionSuite : Test
substitutionMapCompressionSuite =
    let
        a : TypeVar
        a =
            ( TypeVar.Generated 0, TypeVar.Normal )

        b : TypeVar
        b =
            ( TypeVar.Generated 1, TypeVar.Normal )

        -- a -> b -> Int, a chain that would otherwise compress straight to Int.
        subst : SubstitutionMap.SubstitutionMap
        subst =
            SubstitutionMap.test_fromList
                [ ( a, TypeI.TypeVar b )
                , ( b, TypeI.Int )
                ]
    in
    Test.describe "SubstitutionMap: path compression stops at quantified vars"
        [ Test.test "substituting outside any scheme resolves the whole chain" <|
            \() ->
                let
                    ( res, _, _ ) =
                        SubstitutionMap.substituteMono subst (TypeI.TypeVar a)
                in
                res
                    |> Expect.equal TypeI.Int
        , Test.test "substituting a scheme quantified over `b` stops the chain at `b`" <|
            \() ->
                SubstitutionMap.substitute subst (TypeI.Forall [ b ] (TypeI.TypeVar a))
                    |> Tuple.first
                    |> Expect.equal (TypeI.Forall [ b ] (TypeI.TypeVar b))
        ]


{-| `linkTo` deliberately skips union-find rank bookkeeping (perf heuristic only)
but must still maintain let-ranks (generalization correctness).

Naming convention below: `letRank*` = generalization scope depth,
`unionFindRank*` = tree-height heuristic. They are unrelated.

-}
linkToRankSuite : Test
linkToRankSuite =
    let
        childVar : TypeVar
        childVar =
            ( TypeVar.Generated 10, TypeVar.Normal )

        parentVar : TypeVar
        parentVar =
            ( TypeVar.Generated 11, TypeVar.Normal )

        resolve : SubstitutionMap.SubstitutionMap -> TypeVar -> MonoType
        resolve subst var =
            SubstitutionMap.substituteMono subst (TypeI.TypeVar var)
                |> (\( res, _, _ ) -> res)

        unionFindRankOfVar : SubstitutionMap.SubstitutionMap -> TypeVar -> Int
        unionFindRankOfVar subst var =
            SubstitutionMap.unionFindRankOf subst var
    in
    Test.describe "SubstitutionMap: linkTo rank handling"
        [ Test.test "linkTo resolves child to parent" <|
            \() ->
                SubstitutionMap.empty
                    |> SubstitutionMap.linkTo { child = childVar, parent = parentVar }
                    |> (\subst -> resolve subst childVar)
                    |> Expect.equal (TypeI.TypeVar parentVar)
        , Test.test "linkTo leaves union-find ranks at 0 (intentionally skipped)" <|
            \() ->
                let
                    subst : SubstitutionMap.SubstitutionMap
                    subst =
                        SubstitutionMap.empty
                            |> SubstitutionMap.linkTo { child = childVar, parent = parentVar }
                in
                ( unionFindRankOfVar subst childVar
                , unionFindRankOfVar subst parentVar
                )
                    |> Expect.equal ( 0, 0 )
        , Test.test "linkTo lowers parent let-rank to min when child is outer" <|
            \() ->
                let
                    childLetRank : Int
                    childLetRank =
                        0

                    parentLetRank : Int
                    parentLetRank =
                        5

                    subst : SubstitutionMap.SubstitutionMap
                    subst =
                        SubstitutionMap.empty
                            |> SubstitutionMap.stampIdAtLetRank 10 childLetRank
                            |> SubstitutionMap.stampIdAtLetRank 11 parentLetRank
                            |> SubstitutionMap.linkTo { child = childVar, parent = parentVar }
                in
                SubstitutionMap.letRankOf parentVar subst
                    |> Expect.equal (min childLetRank parentLetRank)
        , Test.test "linkTo lowers parent let-rank to min when parent is outer" <|
            \() ->
                let
                    childLetRank : Int
                    childLetRank =
                        7

                    parentLetRank : Int
                    parentLetRank =
                        2

                    subst : SubstitutionMap.SubstitutionMap
                    subst =
                        SubstitutionMap.empty
                            |> SubstitutionMap.stampIdAtLetRank 10 childLetRank
                            |> SubstitutionMap.stampIdAtLetRank 11 parentLetRank
                            |> SubstitutionMap.linkTo { child = childVar, parent = parentVar }
                in
                SubstitutionMap.letRankOf parentVar subst
                    |> Expect.equal (min childLetRank parentLetRank)
        , Test.test "linkTo chain resolves to ultimate parent despite union-find ranks staying 0" <|
            \() ->
                let
                    middleVar : TypeVar
                    middleVar =
                        ( TypeVar.Generated 11, TypeVar.Normal )

                    outerVar : TypeVar
                    outerVar =
                        ( TypeVar.Generated 12, TypeVar.Normal )

                    subst : SubstitutionMap.SubstitutionMap
                    subst =
                        SubstitutionMap.empty
                            |> SubstitutionMap.linkTo { child = childVar, parent = middleVar }
                            |> SubstitutionMap.linkTo { child = middleVar, parent = outerVar }
                in
                ( resolve subst childVar
                , ( unionFindRankOfVar subst childVar
                  , unionFindRankOfVar subst middleVar
                  , unionFindRankOfVar subst outerVar
                  )
                )
                    |> Expect.equal
                        ( TypeI.TypeVar outerVar
                        , ( 0, 0, 0 )
                        )
        , Test.test "union bumps union-find rank on equal merge and merges let-ranks to min" <|
            \() ->
                let
                    aVar : TypeVar
                    aVar =
                        ( TypeVar.Generated 20, TypeVar.Normal )

                    bVar : TypeVar
                    bVar =
                        ( TypeVar.Generated 21, TypeVar.Normal )

                    subst : SubstitutionMap.SubstitutionMap
                    subst =
                        SubstitutionMap.empty
                            |> SubstitutionMap.stampIdAtLetRank 20 3
                            |> SubstitutionMap.stampIdAtLetRank 21 7
                            |> SubstitutionMap.union aVar bVar
                in
                -- Equal union-find ranks: `union a b` links b -> a and bumps a to 1.
                ( resolve subst bVar
                , SubstitutionMap.letRankOf aVar subst
                , unionFindRankOfVar subst aVar
                )
                    |> Expect.equal ( TypeI.TypeVar aVar, 3, 1 )
        , Test.test "union lets taller union-find tree win (contrast: linkTo direction is forced)" <|
            \() ->
                let
                    aVar : TypeVar
                    aVar =
                        ( TypeVar.Generated 20, TypeVar.Normal )

                    bVar : TypeVar
                    bVar =
                        ( TypeVar.Generated 21, TypeVar.Normal )

                    cVar : TypeVar
                    cVar =
                        ( TypeVar.Generated 22, TypeVar.Normal )

                    subst : SubstitutionMap.SubstitutionMap
                    subst =
                        SubstitutionMap.empty
                            |> SubstitutionMap.union aVar bVar
                            |> SubstitutionMap.union aVar cVar
                in
                -- After the first union a has union-find rank 1, c has 0,
                -- so the second union must attach c under a.
                resolve subst cVar
                    |> Expect.equal (TypeI.TypeVar aVar)
        , Test.test "unify Normal with Number keeps the more constrained parent" <|
            \() ->
                let
                    normalMono : MonoType
                    normalMono =
                        TypeI.TypeVar ( TypeVar.Generated 30, TypeVar.Normal )

                    numberMono : MonoType
                    numberMono =
                        TypeI.TypeVar ( TypeVar.Generated 31, TypeVar.Number )
                in
                runUnify Dict.empty [ ( normalMono, numberMono ) ]
                    |> Result.map
                        (\subst ->
                            ( resolve subst ( TypeVar.Generated 30, TypeVar.Normal )
                            , resolve subst ( TypeVar.Generated 31, TypeVar.Number )
                            )
                        )
                    |> Expect.equal (Ok ( numberMono, numberMono ))
        , Test.test "unify Comparable with Appendable resolves both to one fresh CompAppend var" <|
            \() ->
                let
                    comparableMono : MonoType
                    comparableMono =
                        TypeI.TypeVar ( TypeVar.Generated 30, TypeVar.Comparable )

                    appendableMono : MonoType
                    appendableMono =
                        TypeI.TypeVar ( TypeVar.Generated 31, TypeVar.Appendable )
                in
                runUnify Dict.empty [ ( comparableMono, appendableMono ) ]
                    |> Result.map
                        (\subst ->
                            let
                                resA : MonoType
                                resA =
                                    resolve subst ( TypeVar.Generated 30, TypeVar.Comparable )

                                resB : MonoType
                                resB =
                                    resolve subst ( TypeVar.Generated 31, TypeVar.Appendable )
                            in
                            case ( resA, resB ) of
                                ( TypeI.TypeVar ( TypeVar.Generated freshIdA, superA ), TypeI.TypeVar ( TypeVar.Generated freshIdB, superB ) ) ->
                                    ( freshIdA == freshIdB, superA, superB )

                                _ ->
                                    ( False, TypeVar.Normal, TypeVar.Normal )
                        )
                    |> Expect.equal (Ok ( True, TypeVar.CompAppend, TypeVar.CompAppend ))
        ]


{-| Instantiation must replace vars all at the same time, not one after another.

Here if we did it one after another, we'd get #5 -> #0 -> #1 and #0 -> #1.
We want to get #5 -> #0 and #0 -> #1 and end up with (#0, #1).

-}
instantiateIdCollisionRegression : Test
instantiateIdCollisionRegression =
    Test.test "instantiate doesn't chain when a fresh id collides with another bound id" <|
        \() ->
            -- Counter starts at 0, the fresh ids will be #0 and #1
            -- Collision with #0 being already bound.
            State.instantiate
                (TypeI.Forall
                    [ ( TypeVar.Generated 5, TypeVar.Normal )
                    , ( TypeVar.Generated 0, TypeVar.Normal )
                    ]
                    (TypeI.Tuple2 (generatedVar 5) (generatedVar 0))
                )
                |> State.run State.empty
                |> Tuple.first
                |> Expect.equal
                    (Ok
                        (TypeI.Tuple2
                            (generatedVar 0)
                            (generatedVar 1)
                        )
                    )


{-|

    type #0 == type #1
    type #1 == type #0
    ----------------
    both end up being #0 (`a` or such)

-}
composeCycleRegression : Test
composeCycleRegression =
    let
        a : MonoType
        a =
            TypeI.TypeVar ( TypeVar.Generated 0, TypeVar.Normal )

        b : MonoType
        b =
            TypeI.TypeVar ( TypeVar.Generated 1, TypeVar.Normal )
    in
    Test.test "unifying two vars in both directions works" <|
        \() ->
            runUnify Dict.empty [ ( a, b ), ( b, a ) ]
                |> Result.map
                    (\subst ->
                        let
                            ( resA, _, _ ) =
                                SubstitutionMap.substituteMono subst a

                            ( resB, _, _ ) =
                                SubstitutionMap.substituteMono subst b
                        in
                        ( resA, resB )
                    )
                |> Expect.equal (Ok ( a, a ))


importedTypeInferredProperly : Test
importedTypeInferredProperly =
    let
        setModule : Elm.Docs.Module
        setModule =
            { name = "Set"
            , comment = ""
            , unions = [ { name = "Set", comment = "", args = [ "a" ], tags = [] } ]
            , aliases = []
            , values =
                [ { name = "fromList"
                  , comment = ""
                  , tipe =
                        Elm.Type.Lambda
                            (Elm.Type.Type "List.List" [ Elm.Type.Var "comparable" ])
                            (Elm.Type.Type "Set.Set" [ Elm.Type.Var "comparable" ])
                  }
                ]
            , binops = []
            }

        core : Dependency
        core =
            { name = "elm/core"
            , dependencies = []
            , modules = [ setModule ]
            }

        modules : Dict ModuleName String
        modules =
            Dict.singleton [ "Main" ] <|
                String.ExtraExtra.multilineInput """
                module Main exposing (allowedNames)

                import Set exposing (Set)

                allowedNames : Set String
                allowedNames =
                    Set.fromList []
                """
    in
    Test.test "import Set exposing (Set) then using Set, gets inferred correctly" <|
        \() ->
            getDeclTypeWithDeps [ core ] modules [ "Main" ] "allowedNames"
                |> Expect.equal
                    (Ok
                        (Named
                            { package = "elm/core"
                            , moduleName = [ "Set" ]
                            , name = "Set"
                            , arguments = [ String ]
                            }
                        )
                    )


infiniteLoopRegression : Test
infiniteLoopRegression =
    let
        modules : Dict ModuleName String
        modules =
            Dict.singleton [ "Main" ] <|
                String.ExtraExtra.multilineInput """
                module Main exposing (update)

                type alias Window =
                    { pid : Int
                    , position : Int
                    }

                update : List Window -> List Window
                update windows =
                    let
                        updatePosition window =
                            if window.pid == 1 then
                                { window | position = window.position + 1 }

                            else
                                window
                    in
                    List.map updatePosition windows
                """
    in
    Test.test "infinite loop for extensible records - regression test" <|
        \() ->
            getDeclTypeWithDeps [ CoreFixture.core ] modules [ "Main" ] "update"
                |> Result.map Type.toString
                |> Expect.equal (Ok "List Main.Window -> List Main.Window")


aliasParamNameCollisionRegression : Test
aliasParamNameCollisionRegression =
    let
        modules : Dict ModuleName String
        modules =
            Dict.singleton [ "Main" ] <|
                String.ExtraExtra.multilineInput """
                module Main exposing (apply)

                type alias Wrap acc =
                    acc -> acc

                apply : Wrap acc -> acc -> acc
                apply f x =
                    f x
                """
    in
    Test.test "type alias whose own generic param name collides with the caller's generic name (regression test)" <|
        \() ->
            getDeclType modules [ "Main" ] "apply"
                |> Result.map Type.toString
                |> Expect.equal (Ok "Main.Wrap acc -> acc -> acc")


preferredTypeVarNamesFromTypeDeclarations : Test
preferredTypeVarNamesFromTypeDeclarations =
    Test.describe "unannotated declarations keep typevar names from the schemes they were instantiated from (#9)"
        [ Test.test "single module" <|
            \() ->
                let
                    modules : Dict ModuleName String
                    modules =
                        Dict.singleton [ "Main" ] <|
                            String.ExtraExtra.multilineInput """
        module Main exposing (empty)

        type Box item
            = Box (List item)

        empty =
            Box []
        """
                in
                getDeclType modules [ "Main" ] "empty"
                    |> Result.map Type.toString
                    |> Expect.equal (Ok "Main.Box item")
        , Test.test "re-exported through a type alias (FastDict example from the issue)" <|
            \() ->
                let
                    modules : Dict ModuleName String
                    modules =
                        Dict.fromList
                            [ ( [ "Internal" ]
                              , String.ExtraExtra.multilineInput """
            module Internal exposing (Dict(..), InnerDict(..))

            type Dict k v
                = Dict Int (InnerDict k v)

            type InnerDict k v
                = Leaf
                | Node k v (InnerDict k v) (InnerDict k v)
            """
                              )
                            , ( [ "FastDict" ]
                              , String.ExtraExtra.multilineInput """
            module FastDict exposing (Dict, empty)

            import Internal exposing (Dict(..), InnerDict(..))

            type alias Dict k v =
                Internal.Dict k v

            empty =
                Dict 0 Leaf
            """
                              )
                            ]
                in
                getDeclType modules [ "FastDict" ] "empty"
                    |> Result.map Type.toString
                    |> Expect.equal (Ok "Internal.Dict k v")
        , Test.test "names survive through an unannotated function from another module" <|
            \() ->
                let
                    modules : Dict ModuleName String
                    modules =
                        Dict.fromList
                            [ ( [ "Box" ]
                              , String.ExtraExtra.multilineInput """
            module Box exposing (Box, wrap)

            type Box item
                = Box item

            wrap x =
                Box x
            """
                              )
                            , ( [ "Main" ]
                              , String.ExtraExtra.multilineInput """
            module Main exposing (wrapTwice)

            import Box

            wrapTwice x =
                Box.wrap (Box.wrap x)
            """
                              )
                            ]
                in
                getDeclType modules [ "Main" ] "wrapTwice"
                    |> Result.map Type.toString
                    |> Expect.equal (Ok "item -> Box.Box (Box.Box item)")
        , Test.test "annotation names win over names from the body" <|
            \() ->
                let
                    modules : Dict ModuleName String
                    modules =
                        Dict.singleton [ "Main" ] <|
                            String.ExtraExtra.multilineInput """
        module Main exposing (swap)

        type Pair a b
            = Pair a b

        swap : Pair x y -> Pair y x
        swap (Pair p q) =
            Pair q p
        """
                in
                getDeclType modules [ "Main" ] "swap"
                    |> Result.map Type.toString
                    |> Expect.equal (Ok "Main.Pair x y -> Main.Pair y x")
        , Test.test "a name already in use gets a numeric suffix" <|
            \() ->
                let
                    modules : Dict ModuleName String
                    modules =
                        Dict.singleton [ "Main" ] <|
                            String.ExtraExtra.multilineInput """
        module Main exposing (firsts)

        type Pair a b
            = Pair a b

        firsts (Pair x _) (Pair y _) =
            ( x, y )
        """
                in
                getDeclType modules [ "Main" ] "firsts"
                    |> Result.map Type.toString
                    |> Expect.equal (Ok "Main.Pair a b -> Main.Pair a1 b1 -> ( a, a1 )")
        , Test.test "custom types from dependencies" <|
            \() ->
                let
                    modules : Dict ModuleName String
                    modules =
                        Dict.singleton [ "Main" ] <|
                            String.ExtraExtra.multilineInput """
        module Main exposing (none)

        import Platform.Cmd

        none =
            Platform.Cmd.none
        """
                in
                getDeclTypeWithDeps [ CoreFixture.core ] modules [ "Main" ] "none"
                    |> Result.map Type.toString
                    |> Expect.equal (Ok "Platform.Cmd.Cmd msg")
        , Test.test "opaque custom types from dependencies (names come from Dict.map's scheme)" <|
            \() ->
                let
                    modules : Dict ModuleName String
                    modules =
                        Dict.singleton [ "Main" ] <|
                            String.ExtraExtra.multilineInput """
        module Main exposing (keepValues)

        import Dict

        keepValues d =
            Dict.map (\\_ v -> v) d
        """
                in
                getDeclTypeWithDeps [ CoreFixture.core ] modules [ "Main" ] "keepValues"
                    |> Result.map Type.toString
                    |> Expect.equal (Ok "Dict.Dict k v1 -> Dict.Dict k v1")
        , Test.test "dependency function keeps its own typevar names" <|
            \() ->
                let
                    modules : Dict ModuleName String
                    modules =
                        Dict.singleton [ "Main" ] <|
                            String.ExtraExtra.multilineInput """
        module Main exposing (mapper)

        import Dict

        mapper =
            Dict.map
        """
                in
                getDeclTypeWithDeps [ CoreFixture.core ] modules [ "Main" ] "mapper"
                    |> Result.map Type.toString
                    |> Expect.equal (Ok "(k -> v1 -> v2) -> Dict.Dict k v1 -> Dict.Dict k v2")
        , Test.test "dependency type nested in a project type" <|
            \() ->
                let
                    modules : Dict ModuleName String
                    modules =
                        Dict.singleton [ "Main" ] <|
                            String.ExtraExtra.multilineInput """
        module Main exposing (wrap)

        import Platform.Cmd

        type Box item
            = Box item

        wrap =
            Box Platform.Cmd.none
        """
                in
                getDeclTypeWithDeps [ CoreFixture.core ] modules [ "Main" ] "wrap"
                    |> Result.map Type.toString
                    |> Expect.equal (Ok "Main.Box (Platform.Cmd.Cmd msg)")
        , Test.test "dependency type nested in a project type - implicit import" <|
            \() ->
                let
                    modules : Dict ModuleName String
                    modules =
                        Dict.singleton [ "Main" ] <|
                            String.ExtraExtra.multilineInput """
        module Main exposing (wrap)

        type Box item
            = Box item

        wrap =
            Box Cmd.none
        """
                in
                getDeclTypeWithDeps [ CoreFixture.core ] modules [ "Main" ] "wrap"
                    |> Result.map Type.toString
                    |> Expect.equal (Ok "Main.Box (Platform.Cmd.Cmd msg)")
        ]


letBoundTypeVarNamesMatchEnclosingDeclarationRegression : Test
letBoundTypeVarNamesMatchEnclosingDeclarationRegression =
    Test.test "a let-bound function's typevars are named the same as in its enclosing declaration (miniBill/elm-fast-dict FastDict.merge without annotations)" <|
        \() ->
            let
                source : String
                source =
                    String.ExtraExtra.multilineInput """
module Main exposing (merge)

type Dict k v
    = Dict (List ( k, v ))

toList : Dict k v -> List ( k, v )
toList (Dict list) =
    list

foldl : (k -> v -> b -> b) -> b -> Dict k v -> b
foldl func acc (Dict list) =
    List.foldl (\\( k, v ) a -> func k v a) acc list

merge leftStep bothStep rightStep leftDict rightDict initialResult =
    let
        stepState rKey rValue ( list, result ) =
            case list of
                [] ->
                    ( list, rightStep rKey rValue result )

                ( lKey, lValue ) :: rest ->
                    if lKey < rKey then
                        stepState rKey rValue ( rest, leftStep lKey lValue result )

                    else if lKey > rKey then
                        ( list, rightStep rKey rValue result )

                    else
                        ( rest, bothStep lKey lValue rValue result )

        ( leftovers, intermediateResult ) =
            foldl stepState ( toList leftDict, initialResult ) rightDict
    in
    List.foldl (\\( k, v ) result -> leftStep k v result) intermediateResult leftovers
"""
            in
            case
                parseModules (Dict.singleton [ "Main" ] source)
                    |> Result.andThen (Dict.values >> buildProject Nothing [ CoreFixture.core.name ] [ CoreFixture.core ])
            of
                Err err ->
                    Expect.fail ("Should infer: " ++ Debug.toString err)

                Ok proj ->
                    let
                        stepStateRow : Int
                        stepStateRow =
                            String.lines source
                                |> List.indexedMap Tuple.pair
                                |> List.filter (\( _, line ) -> String.startsWith "        stepState rKey" line)
                                |> List.head
                                |> Maybe.map (\( index, _ ) -> index + 1)
                                |> Maybe.withDefault -1
                    in
                    ( getDeclTypeWithDeps
                        [ CoreFixture.core ]
                        (Dict.singleton [ "Main" ] source)
                        [ "Main" ]
                        "merge"
                        |> Result.map Type.toString
                    , Elm.TypeInference.getType [ "Main" ]
                        { start = { row = stepStateRow, column = 9 }
                        , end = { row = stepStateRow, column = 18 }
                        }
                        proj
                        |> Tuple.first
                        |> Result.map Type.toString
                    )
                        |> Expect.equal
                            ( Ok "(comparable -> v -> b -> b) -> (comparable -> v -> v1 -> b -> b) -> (comparable -> v1 -> b -> b) -> Main.Dict comparable v -> Main.Dict comparable v1 -> b -> b"
                            , Ok "comparable -> v1 -> ( List ( comparable, v ), b ) -> ( List ( comparable, v ), b )"
                            )


{-| Type of the first `name = ...` or `name arg = ...` let binding's name in `source`.
-}
letBindingType : String -> String -> Result String String
letBindingType source name =
    parseModules (Dict.singleton [ "Main" ] source)
        |> Result.andThen (Dict.values >> buildProject Nothing [ CoreFixture.core.name ] [ CoreFixture.core ])
        |> Result.mapError Debug.toString
        |> Result.andThen
            (\proj ->
                let
                    range : Range
                    range =
                        String.lines source
                            |> List.indexedMap Tuple.pair
                            |> List.filter (\( _, line ) -> String.startsWith (name ++ " ") (String.trimLeft line) && String.contains "=" line)
                            |> List.head
                            |> Maybe.map
                                (\( index, line ) ->
                                    let
                                        column : Int
                                        column =
                                            String.length line - String.length (String.trimLeft line) + 1
                                    in
                                    { start = { row = index + 1, column = column }
                                    , end = { row = index + 1, column = column + String.length name }
                                    }
                                )
                            |> Maybe.withDefault
                                { start = { row = -1, column = -1 }
                                , end = { row = -1, column = -1 }
                                }
                in
                Elm.TypeInference.getType [ "Main" ] range proj
                    |> Tuple.first
                    |> Result.mapError Debug.toString
                    |> Result.map Type.toString
            )


topLevelType : String -> String -> Result String String
topLevelType source name =
    getDeclTypeWithDeps [ CoreFixture.core ] (Dict.singleton [ "Main" ] source) [ "Main" ] name
        |> Result.mapError Debug.toString
        |> Result.map Type.toString


letBoundTypeVarReusesNonInterferingNamesRegression : Test
letBoundTypeVarReusesNonInterferingNamesRegression =
    let
        source : String
        source =
            String.ExtraExtra.multilineInput """
module Main exposing (a, b)

a : number
a =
    let
        x = 1
        y = ""
        z = ( x, 2 )
    in
    2

b =
    let
        w = 1
    in
    ( w, 2 )
"""
    in
    Test.describe "a let-bound typevar reuses a name already used elsewhere in the declaration if the two never appear in the same type"
        [ Test.test "`number` taken by the annotation" <|
            \() ->
                letBindingType source "x"
                    |> Expect.equal (Ok "number")
        , Test.test "unrelated let binding is unaffected" <|
            \() ->
                letBindingType source "y"
                    |> Expect.equal (Ok "String")
        , Test.test "typevars in the same type still get distinct names" <|
            \() ->
                letBindingType source "z"
                    |> Expect.equal (Ok "( number, number1 )")
        , Test.test "`number` taken by the unannotated declaration's own type" <|
            \() ->
                ( topLevelType source "b"
                , letBindingType source "w"
                )
                    |> Expect.equal
                        ( Ok "( number, number1 )"
                        , Ok "number"
                        )
        ]


{-| Elm scopes `let` annotation typevars to the enclosing annotations:

    f : a -> a
    f x =
        let
            y : a
            -- the same `a` as in `f`
            y =
                x
        in
        y

So the names we show must be ones that would compile if written as annotations.

-}
letBoundTypeVarNamesAreValidAnnotationsRegression : Test
letBoundTypeVarNamesAreValidAnnotationsRegression =
    Test.describe "let-bound typevar names are valid under Elm's annotation typevar scoping"
        [ Test.test "let-polymorphic binding used at another type than the enclosing annotation's var can't borrow its name" <|
            \() ->
                -- `id : a -> a` would scope `a` to `f`'s and make `id 1` fail.
                letBindingType
                    (String.ExtraExtra.multilineInput """
module Main exposing (f)

f : a -> ( number, a )
f v =
    let
        id w = w
    in
    ( id 1, id v )
""")
                    "id"
                    |> Expect.equal (Ok "b -> b")
        , Test.test "let-polymorphic binding used only at the enclosing annotation's var can borrow its name" <|
            \() ->
                letBindingType
                    (String.ExtraExtra.multilineInput """
module Main exposing (f)

f : a -> a
f v =
    let
        id w = w
    in
    id v
""")
                    "id"
                    |> Expect.equal (Ok "a -> a")
        , Test.test "unannotated declaration can't borrow an inner annotation's name if that would change the inner binding's meaning" <|
            \() ->
                -- `m : number -> ( number, Float )` would scope `x`'s `number` to `m`'s and make `x + 1.5` fail.
                let
                    source : String
                    source =
                        String.ExtraExtra.multilineInput """
module Main exposing (m)

m n =
    let
        x : number
        x = 1
    in
    ( n + 1, x + 1.5 )
"""
                in
                ( topLevelType source "m"
                , letBindingType source "x"
                )
                    |> Expect.equal
                        ( Ok "number1 -> ( number1, Float )"
                        , Ok "number"
                        )
        , Test.test "unannotated declaration can borrow an inner annotation's name if the inner binding is only used at that var" <|
            \() ->
                let
                    source : String
                    source =
                        String.ExtraExtra.multilineInput """
module Main exposing (m)

m n =
    let
        x : number
        x = 1
    in
    n + x
"""
                in
                ( topLevelType source "m"
                , letBindingType source "x"
                )
                    |> Expect.equal
                        ( Ok "number -> number"
                        , Ok "number"
                        )
        , Test.test "sibling lets don't scope over each other" <|
            \() ->
                -- Annotating `z : number` is fine: `x`'s let doesn't enclose `z`'s.
                let
                    source : String
                    source =
                        String.ExtraExtra.multilineInput """
module Main exposing (f)

f : Int
f =
    let
        x = 1

        y =
            let
                z = 2
            in
            z + 1.5
    in
    0
"""
                in
                ( letBindingType source "x"
                , letBindingType source "y"
                , letBindingType source "z"
                )
                    |> Expect.equal
                        ( Ok "number"
                        , Ok "Float"
                        , Ok "number"
                        )
        , Test.test "the unannotated declaration's own type scopes over nested lets too" <|
            \() ->
                -- `f : number` + `z : number` would make `z + 1.5` fail.
                let
                    source : String
                    source =
                        String.ExtraExtra.multilineInput """
module Main exposing (f)

f =
    let
        x = 1

        y =
            let
                z = 2
            in
            z + 1.5
    in
    x
"""
                in
                ( topLevelType source "f"
                , letBindingType source "x"
                , letBindingType source "z"
                )
                    |> Expect.equal
                        ( Ok "number"
                        , Ok "number"
                        , Ok "number1"
                        )
        , Test.test "nested let under the enclosing annotation's var" <|
            \() ->
                -- `z : number` would scope to `f`'s `number`, and `z + 1.5` would fail.
                let
                    source : String
                    source =
                        String.ExtraExtra.multilineInput """
module Main exposing (f)

f : number -> number
f n =
    let
        y =
            let
                z = 2
            in
            z + 1.5
    in
    n
"""
                in
                ( letBindingType source "y"
                , letBindingType source "z"
                )
                    |> Expect.equal
                        ( Ok "Float"
                        , Ok "number1"
                        )
        ]


recordConstructorFunctionRegression : Test
recordConstructorFunctionRegression =
    Test.test "a record type alias's own module can call it as a constructor function" <|
        \() ->
            let
                modules : Dict ModuleName String
                modules =
                    Dict.singleton [ "Main" ] <|
                        String.ExtraExtra.multilineInput """
    module Main exposing (main)

    type alias Foo =
        { a : Int
        , b : String
        }

    main : Foo
    main =
        Foo 1 "x"
    """
            in
            getDeclType modules [ "Main" ] "main"
                |> Result.map Type.toString
                |> Expect.equal (Ok "Main.Foo")


unionConstructorReexposeRegression : Test
unionConstructorReexposeRegression =
    Test.test "a union constructor re-exported via `exposing (Foo(..))` resolves unqualified in an importing module" <|
        \() ->
            let
                modules : Dict ModuleName String
                modules =
                    Dict.fromList
                        [ ( [ "A" ]
                          , String.ExtraExtra.multilineInput """
        module A exposing (Foo(..))

        type Foo
            = Foo Int
        """
                          )
                        , ( [ "Main" ]
                          , String.ExtraExtra.multilineInput """
        module Main exposing (main)

        import A exposing (Foo(..))

        main : Foo
        main =
            Foo 1
        """
                          )
                        ]
            in
            getDeclType modules [ "Main" ] "main"
                |> Result.map Type.toString
                |> Expect.equal (Ok "A.Foo")


recordConstructorReexposeRegression : Test
recordConstructorReexposeRegression =
    Test.test "a record type alias's implicit constructor re-exported via `exposing (Bar)` resolves unqualified in an importing module" <|
        \() ->
            let
                modules : Dict ModuleName String
                modules =
                    Dict.fromList
                        [ ( [ "A" ]
                          , String.ExtraExtra.multilineInput """
        module A exposing (Bar)

        type alias Bar =
            { x : Int }
        """
                          )
                        , ( [ "Main" ]
                          , String.ExtraExtra.multilineInput """
        module Main exposing (main)

        import A exposing (Bar)

        main : Bar
        main =
            Bar 1
        """
                          )
                        ]
            in
            getDeclType modules [ "Main" ] "main"
                |> Result.map Type.toString
                |> Expect.equal (Ok "A.Bar")


unexposedUnionConstructorIsntFound : Test
unexposedUnionConstructorIsntFound =
    Test.test "union type exposed without `(..)` does not let an importing module use its constructor unqualified" <|
        \() ->
            let
                modules : Dict ModuleName String
                modules =
                    Dict.fromList
                        [ ( [ "A" ]
                          , String.ExtraExtra.multilineInput """
        module A exposing (Foo)

        type Foo
            = Foo Int
        """
                          )
                        , ( [ "Main" ]
                          , String.ExtraExtra.multilineInput """
        module Main exposing (main)

        import A exposing (Foo)

        main =
            Foo 1
        """
                          )
                        ]
            in
            getDeclType modules [ "Main" ] "main"
                |> Result.map Type.toString
                |> Expect.equal
                    (Err
                        (CouldntInfer
                            { moduleName = [ "Main" ]
                            , declarationNames = []
                            , details =
                                VarNotFound
                                    { usedIn = [ "Main" ]
                                    , varName = "Foo"
                                    }
                            }
                        )
                    )


letErrorsNameTheEnclosingDeclaration : Test
letErrorsNameTheEnclosingDeclaration =
    Test.describe "type errors inside `let` name the enclosing top-level declaration"
        [ Test.test "let function" <|
            \() ->
                getDeclTypeWithDeps [ CoreFixture.core ]
                    (Dict.fromList
                        [ ( [ "Main" ]
                          , String.ExtraExtra.multilineInput """
        module Main exposing (outer)

        outer : Int
        outer =
            let
                inner = 1 + "a"
            in
            inner
        """
                          )
                        ]
                    )
                    [ "Main" ]
                    "outer"
                    |> Expect.equal
                        (Err
                            (CouldntInfer
                                { moduleName = [ "Main" ]
                                , declarationNames = [ "outer" ]
                                , details = ConstraintMismatch (TypeVar "number") String
                                }
                            )
                        )
        , Test.test "let destructuring" <|
            \() ->
                getDeclTypeWithDeps [ CoreFixture.core ]
                    (Dict.fromList
                        [ ( [ "Main" ]
                          , String.ExtraExtra.multilineInput """
        module Main exposing (outer)

        outer : Int
        outer =
            let
                ( a, b ) = 1 + "a"
            in
            a
        """
                          )
                        ]
                    )
                    [ "Main" ]
                    "outer"
                    |> Expect.equal
                        (Err
                            (CouldntInfer
                                { moduleName = [ "Main" ]
                                , declarationNames = [ "outer" ]
                                , details = ConstraintMismatch (TypeVar "number") String
                                }
                            )
                        )
        , Test.test "mutually recursive group lists every member" <|
            \() ->
                getDeclTypeWithDeps [ CoreFixture.core ]
                    (Dict.fromList
                        [ ( [ "Main" ]
                          , String.ExtraExtra.multilineInput """
        module Main exposing (ping, pong)

        ping n =
            let
                bad = 1 + "a"
            in
            pong n

        pong n =
            ping n
        """
                          )
                        ]
                    )
                    [ "Main" ]
                    "ping"
                    |> Expect.equal
                        (Err
                            (CouldntInfer
                                { moduleName = [ "Main" ]
                                , declarationNames = [ "pong", "ping" ]
                                , details = ConstraintMismatch (TypeVar "number") String
                                }
                            )
                        )
        ]


unionConstructorShadowedByAliasRegression : Test
unionConstructorShadowedByAliasRegression =
    Test.test "a union constructor sharing its name with a type alias in the same exposing list still resolves (MackeyRMS-elm-ui-with-context Internal.Attr/Attribute)" <|
        \() ->
            let
                modules : Dict ModuleName String
                modules =
                    Dict.fromList
                        [ ( [ "A" ]
                          , String.ExtraExtra.multilineInput """
        module A exposing (Attr(..), Attribute)

        type Attr
            = Attribute Int

        type alias Attribute =
            Attr
        """
                          )
                        , ( [ "Main" ]
                          , String.ExtraExtra.multilineInput """
        module Main exposing (main)

        import A exposing (Attr(..), Attribute)

        main =
            Attribute 1
        """
                          )
                        ]
            in
            getDeclType modules [ "Main" ] "main"
                |> Result.map Type.toString
                |> Expect.equal (Ok "A.Attr")


selectiveUnionImportRegression : Test
selectiveUnionImportRegression =
    Test.test "importing only ScreenSize(..) does not bring Center into scope (EdutainmentLIVE-elm-bootstrap Bootstrap.Text)" <|
        \() ->
            let
                modules : Dict ModuleName String
                modules =
                    Dict.fromList
                        [ ( [ "Gen" ]
                          , String.ExtraExtra.multilineInput """
        module Gen exposing (ScreenSize(..), HorizontalAlign(..))

        type ScreenSize
            = XS
            | SM

        type HorizontalAlign
            = Left
            | Center
            | Right
        """
                          )
                        , ( [ "TextInternal" ]
                          , String.ExtraExtra.multilineInput """
        module TextInternal exposing (TextAlignDir(..))

        type TextAlignDir
            = Left
            | Center
            | Right
        """
                          )
                        , ( [ "Main" ]
                          , String.ExtraExtra.multilineInput """
        module Main exposing (main)

        import Gen exposing (ScreenSize(..))
        import TextInternal exposing (TextAlignDir(..))

        main =
            Center
        """
                          )
                        ]
            in
            getDeclType modules [ "Main" ] "main"
                |> Result.map Type.toString
                |> Expect.equal (Ok "TextInternal.TextAlignDir")


shadowedListRegression : Test
shadowedListRegression =
    Test.test "a local two-parameter List alias shadows the implicit List type (Cindiary/elm-id)" <|
        \() ->
            getDeclType
                (Dict.fromList
                    [ ( [ "CoreHelper" ]
                      , String.ExtraExtra.multilineInput """
        module CoreHelper exposing (CoreList)

        type alias CoreList value =
            List value
        """
                      )
                    , ( [ "Main" ]
                      , String.ExtraExtra.multilineInput """
        module Main exposing (List, singleton)

        import CoreHelper

        type alias List id value =
            CoreHelper.CoreList ( id, value )

        singleton : id -> value -> List id value
        singleton id value =
            [ ( id, value ) ]
        """
                      )
                    ]
                )
                [ "Main" ]
                "singleton"
                |> Result.map Type.toString
                |> Expect.equal (Ok "id -> value -> Main.List id value")


duplicateImportAliasRegression : Test
duplicateImportAliasRegression =
    Test.test "two different modules imported under the same alias resolve a qualified type and constructor to whichever one actually declares it (regression test)" <|
        \() ->
            let
                modules : Dict ModuleName String
                modules =
                    Dict.fromList
                        [ ( [ "A" ]
                          , String.ExtraExtra.multilineInput """
        module A exposing (Placeholder)

        type alias Placeholder =
            Int
        """
                          )
                        , ( [ "B" ]
                          , String.ExtraExtra.multilineInput """
        module B exposing (Bar(..), Baz)

        type alias Baz =
            { x : Int }

        type Bar
            = Only
        """
                          )
                        , ( [ "Main" ]
                          , String.ExtraExtra.multilineInput """
        module Main exposing (value, useBaz)

        import A as M
        import B as M

        useBaz : M.Baz -> Int
        useBaz r =
            r.x

        value : M.Bar
        value =
            M.Only
        """
                          )
                        ]
            in
            Expect.all
                [ \() ->
                    getDeclType modules [ "Main" ] "useBaz"
                        |> Result.map Type.toString
                        |> Expect.equal (Ok "B.Baz -> Int")
                , \() ->
                    getDeclType modules [ "Main" ] "value"
                        |> Result.map Type.toString
                        |> Expect.equal (Ok "B.Bar")
                ]
                ()


duplicateImportAliasValueRegression : Test
duplicateImportAliasValueRegression =
    Test.test "two different modules imported under the same alias resolve a qualified value to whichever one actually exposes it (phollyer/elm-motion regression test)" <|
        \() ->
            let
                modules : Dict ModuleName String
                modules =
                    Dict.fromList
                        [ ( [ "BuilderTranslate" ]
                            -- Note this module doesn't expose `default`.
                          , String.ExtraExtra.multilineInput """
        module BuilderTranslate exposing (fromTriple)

        default : Float
        default =
            0.0

        fromTriple : ( Float, Float, Float ) -> Float
        fromTriple ( x, _, _ ) =
            x
        """
                          )
                        , ( [ "PropertyTranslate" ]
                          , String.ExtraExtra.multilineInput """
        module PropertyTranslate exposing (Translate, default, toRecord)

        type Translate
            = Translate { x : Float, y : Float, z : Float }

        default : Translate
        default =
            Translate { x = 0, y = 0, z = 0 }

        toRecord : Translate -> { x : Float, y : Float, z : Float }
        toRecord (Translate coords) =
            coords
        """
                          )
                        , ( [ "Main" ]
                          , String.ExtraExtra.multilineInput """
        module Main exposing (current)

        import BuilderTranslate as Translate
        import PropertyTranslate as Translate

        current : Translate.Translate -> { x : Float, y : Float, z : Float }
        current t =
            Translate.toRecord t

        fallback : Translate.Translate
        fallback =
            Translate.default
        """
                          )
                        ]
            in
            Expect.all
                [ \() ->
                    getDeclType modules [ "Main" ] "current"
                        |> Result.map Type.toString
                        |> Expect.equal (Ok "PropertyTranslate.Translate -> { x : Float, y : Float, z : Float }")
                , \() ->
                    getDeclType modules [ "Main" ] "fallback"
                        |> Result.map Type.toString
                        |> Expect.equal (Ok "PropertyTranslate.Translate")
                ]
                ()


importWithSpecificExposes : Test
importWithSpecificExposes =
    Test.test "a lambda parameter isn't confused with an unrelated value from a dependency imported only for its type" <|
        \() ->
            let
                decoderModule : Elm.Docs.Module
                decoderModule =
                    { name = "Json.Decode"
                    , comment = ""
                    , unions = [ { name = "Decoder", comment = "", args = [ "a" ], tags = [] } ]
                    , aliases = []
                    , values =
                        [ { name = "value"
                          , comment = ""
                          , tipe = Elm.Type.Type "Json.Decode.Decoder" [ Elm.Type.Type "Basics.Int" [] ]
                          }
                        ]
                    , binops = []
                    }

                pkg : Dependency
                pkg =
                    { name = "elm/json"
                    , dependencies = []
                    , modules = [ decoderModule ]
                    }

                modules : Dict ModuleName String
                modules =
                    Dict.singleton [ "Main" ] <|
                        String.ExtraExtra.multilineInput """
    module Main exposing (attributeToString)

    import Json.Decode exposing (Decoder)

    attributeToString : ( String, String ) -> String
    attributeToString ( name, value ) =
        value
    """
            in
            getDeclTypeWithDeps [ pkg ] modules [ "Main" ] "attributeToString"
                |> Result.map Type.toString
                |> Expect.equal (Ok "( String, String ) -> String")


extensibleRecordRegression : Test
extensibleRecordRegression =
    Test.test "extensible record nesting" <|
        \() ->
            let
                modules : Dict ModuleName String
                modules =
                    Dict.singleton [ "Main" ] <|
                        String.ExtraExtra.multilineInput """
        module Main exposing ( Entity, applyForce )

        import Dict exposing (Dict)

        type alias Entity comparable a =
            { a
                | x : Float
                , y : Float
                , id : comparable
            }

        applyForce : Dict comparable (Entity comparable a) -> Dict comparable (Entity comparable a)
        applyForce entities =
            Dict.map (\\_ ent -> { ent | x = ent.x, y = ent.y }) entities
        """
            in
            getDeclTypeWithDeps [ CoreFixture.core ] modules [ "Main" ] "applyForce"
                |> Result.map Type.toString
                |> Expect.equal (Ok "Dict.Dict comparable (Main.Entity comparable a) -> Dict.Dict comparable (Main.Entity comparable a)")


extensibleAliasOverlapRegression : Test
extensibleAliasOverlapRegression =
    Test.test "extensible alias applied to a record already containing its fields (Confidenceman02-elm-select)" <|
        \() ->
            getDeclType
                (Dict.singleton [ "Main" ]
                    (String.ExtraExtra.multilineInput """
        module Main exposing (..)

        type alias Base =
            { value : String, x : String, y : String }

        type alias Ext compatible =
            { compatible | value : String, x : String }

        type alias Px =
            Base

        foo : Ext Px
        foo =
            { value = "", x = "", y = "" }
        """)
                )
                [ "Main" ]
                "foo"
                |> Expect.ok


customUnionExtensibleAccessRegression : Test
customUnionExtensibleAccessRegression =
    Test.test "two constructors sharing an extensible base with a `comparable` param (Confidenceman02-elm-select basicMenuItem/customMenuItem)" <|
        \() ->
            getDeclType
                (Dict.singleton [ "Main" ]
                    (String.ExtraExtra.multilineInput """
        module Main exposing (..)

        type alias Base comparable =
            { comparable | b : Int }

        type alias C1 item =
            { item : item, label : String }

        type alias C2 item =
            { item : item, label : String, view : String }

        type U item
            = A (Base (C1 item))
            | B (Base (C2 item))

        f : C2 item -> U item
        f i =
            B
                { item = i.item
                , label = i.label
                , view = i.view
                , b = 1
                }

        g : C1 item -> U item
        g bsc =
            A
                { item = bsc.item
                , label = bsc.label
                , b = 1
                }
        """)
                )
                [ "Main" ]
                "g"
                |> Expect.ok


annotationsCheckedAgainstBodiesSuite : Test
annotationsCheckedAgainstBodiesSuite =
    let
        checkError : String -> Test
        checkError code =
            Test.test code <|
                \() ->
                    getDeclType
                        (Dict.singleton [ "Main" ] (String.ExtraExtra.multilineInput code))
                        [ "Main" ]
                        "x"
                        |> Expect.err
    in
    Test.describe "annotations are checked against their expressions"
        [ checkError """
            module Main exposing (x)

            x : Int
            x = "nope"
            """
        , checkError """
            module Main exposing (x)

            x : Int -> Int
            x = \\n -> "oops"
            """
        , checkError """
            module Main exposing (x)

            x : Int -> Int
            x = 1
            """
        , checkError """
            module Main exposing (x)

            x : { a : Int }
            x = { a = "oops" }
            """
        , checkError """
            module Main exposing (x)

            x : { a : Int }
            x = { b = 1 }
            """
        , checkError """
            module Main exposing (x)

            x : List Int
            x = [ 1, "oops" ]
            """
        , checkError """
            module Main exposing (x)

            x : Int
            x = ( 1, 2 )
            """
        , checkError """
            module Main exposing (x)

            x : comparable
            x = { a = 1 }
            """
        , -- This one has some history: https://github.com/intellij-elm/intellij-elm/issues/482
          Test.test "extensible-record type param over a closed record loses its tail field" <|
            \() ->
                getDeclType
                    (Dict.singleton [ "Main" ]
                        (String.ExtraExtra.multilineInput """
          module Main exposing (..)

          type Foo a = Foo (Outer a)
          type alias Outer a = { a | f1 : () }
          type alias Record = { f1 : () }

          foo : Foo Record
          foo =
              Foo { f1 = () }
          """)
                    )
                    [ "Main" ]
                    "foo"
                    |> Expect.err
        , Test.test "a let-bound function's annotation is checked against its body too" <|
            \() ->
                getDeclType
                    (Dict.singleton [ "Main" ] (String.ExtraExtra.multilineInput """
            module Main exposing (main)

            main =
                let
                    x : Int
                    x = "nope"
                in
                x
            """))
                    [ "Main" ]
                    "main"
                    |> Expect.err
        , checkError """
            module Main exposing (x)

            f : Int -> Int
            f n = n

            x = f "hi"
            """
        , checkError """
            module Main exposing (x)

            f : Int -> Int
            f n = n

            g : String -> String
            g s = f s

            x = 1
            """
        , checkError """
            module Main exposing (x)

            f : Int -> Int
            f n = n

            x : String
            x = f 1
            """
        , checkError """
            module Main exposing (x)

            x : number
            x = 1.0
            """
        , Test.test "an annotation that the body satisfies is fine (identity)" <|
            \() ->
                getDeclType
                    (Dict.singleton [ "Main" ] (String.ExtraExtra.multilineInput """
            module Main exposing (x)

            x : a -> a
            x = \\y -> y
            """))
                    [ "Main" ]
                    "x"
                    |> Result.map Type.toString
                    |> Expect.equal (Ok "a -> a")
        , Test.test "a polymorphic literal can satisfy a more specific annotation (Float = 1)" <|
            \() ->
                getDeclType
                    (Dict.singleton [ "Main" ] (String.ExtraExtra.multilineInput """
            module Main exposing (x)

            x : Float
            x = 1
            """))
                    [ "Main" ]
                    "x"
                    |> Result.map Type.toString
                    |> Expect.equal (Ok "Float")
        ]


kernelSuite : Test
kernelSuite =
    let
        kernelModule : String -> String
        kernelModule body =
            String.ExtraExtra.multilineInput
                ("""
                module Main exposing (x)

                import Elm.Kernel.Browser

                x : Int
                x =
                """ ++ body)

        kernelModules : String -> Dict ModuleName String
        kernelModules body =
            Dict.singleton [ "Main" ] (kernelModule body)

        inferAs : Maybe String -> String -> Result TestError Type
        inferAs pkg body =
            getDeclTypeWithPackage pkg [] [] (kernelModules body) [ "Main" ] "x"
    in
    Test.describe "Elm.Kernel.* is an unbound var when allowed"
        [ Test.test "elm/browser may use kernel (trusts the annotation)" <|
            \() ->
                inferAs (Just "elm/browser")
                    "    Elm.Kernel.Browser.call \"focus\""
                    |> Result.map Type.toString
                    |> Expect.equal (Ok "Int")
        , Test.test "elm-explorations/test may use kernel" <|
            \() ->
                inferAs (Just "elm-explorations/test")
                    "    Elm.Kernel.Browser.call \"focus\""
                    |> Result.map Type.toString
                    |> Expect.equal (Ok "Int")
        , Test.test "the author's own program (Nothing) may use kernel" <|
            \() ->
                inferAs Nothing
                    "    Elm.Kernel.Browser.call \"focus\""
                    |> Result.map Type.toString
                    |> Expect.equal (Ok "Int")
        , Test.test "other packages may not use kernel" <|
            \() ->
                inferAs (Just "someone/else")
                    "    Elm.Kernel.Browser.call \"focus\""
                    |> Expect.err
        , Test.test "elm-tools prefix does not count as elm/" <|
            \() ->
                inferAs (Just "elm-tools/thing")
                    "    Elm.Kernel.Browser.call \"focus\""
                    |> Expect.err
        , Test.test "kernel alias (import as K) works when allowed" <|
            \() ->
                getDeclTypeWithPackage (Just "elm/core")
                    []
                    []
                    (Dict.singleton [ "Main" ]
                        (String.ExtraExtra.multilineInput """
            module Main exposing (x)

            import Elm.Kernel.Utils as K

            x : Int
            x = K.equal 1 2
            """)
                    )
                    [ "Main" ]
                    "x"
                    |> Result.map Type.toString
                    |> Expect.equal (Ok "Int")
        , Test.test "kernel alias is rejected when not allowed" <|
            \() ->
                getDeclTypeWithPackage (Just "someone/else")
                    []
                    []
                    (Dict.singleton [ "Main" ]
                        (String.ExtraExtra.multilineInput """
            module Main exposing (x)

            import Elm.Kernel.Utils as K

            x : Int
            x = K.equal 1 2
            """)
                    )
                    [ "Main" ]
                    "x"
                    |> Expect.err
        , Test.test "non-kernel unknown vars still fail even when kernel is allowed" <|
            \() ->
                getDeclTypeWithPackage (Just "elm/core")
                    []
                    []
                    (Dict.singleton [ "Main" ]
                        (String.ExtraExtra.multilineInput """
            module Main exposing (x)

            x : Int
            x = someUnknownFunction 1
            """)
                    )
                    [ "Main" ]
                    "x"
                    |> Expect.err
        , Test.test "kernel module still works when imported (liveness)" <|
            \() ->
                getDeclTypeWithPackage (Just "elm/browser")
                    []
                    []
                    (Dict.singleton [ "Main" ]
                        (String.ExtraExtra.multilineInput """
            module Main exposing (x)

            import Elm.Kernel.Browser

            x : Int
            x = Elm.Kernel.Browser.call "focus"
            """)
                    )
                    [ "Main" ]
                    "x"
                    |> Result.map Type.toString
                    |> Expect.equal (Ok "Int")
        , Test.test "kernel works without its import, matching the compiler (elm/browser's History uses Elm.Kernel.Json with no import)" <|
            \() ->
                getDeclTypeWithPackage (Just "elm/browser")
                    []
                    []
                    (Dict.singleton [ "Main" ]
                        (String.ExtraExtra.multilineInput """
            module Main exposing (x)

            x : Int
            x = Elm.Kernel.Browser.call "focus"
            """)
                    )
                    [ "Main" ]
                    "x"
                    |> Result.map Type.toString
                    |> Expect.equal (Ok "Int")
        , Test.test "any kernel module is usable once kernel is allowed, regardless of which kernel imports exist" <|
            \() ->
                getDeclTypeWithPackage (Just "elm/browser")
                    []
                    []
                    (Dict.singleton [ "Main" ]
                        (String.ExtraExtra.multilineInput """
            module Main exposing (x)

            import Elm.Kernel.Browser

            x : Int
            x = Elm.Kernel.Utils.equal 1 2
            """)
                    )
                    [ "Main" ]
                    "x"
                    |> Result.map Type.toString
                    |> Expect.equal (Ok "Int")
        ]


effectSuite : Test
effectSuite =
    let
        commandModule : String
        commandModule =
            String.ExtraExtra.multilineInput """
            effect module Main where { command = MyCmd } exposing (x)

            import Platform.Cmd exposing (Cmd)

            type MyCmd msg
                = Foo msg

            x : MyCmd msg -> Cmd msg
            x c =
                command c
            """

        subscriptionModule : String
        subscriptionModule =
            String.ExtraExtra.multilineInput """
            effect module Main where { subscription = MySub } exposing (x)

            import Platform.Sub exposing (Sub)

            type MySub msg
                = Bar msg

            x : MySub msg -> Sub msg
            x s =
                subscription s
            """

        bothModule : String
        bothModule =
            String.ExtraExtra.multilineInput """
            effect module Main where { command = MyCmd, subscription = MySub } exposing (x, y)

            import Platform.Cmd exposing (Cmd)
            import Platform.Sub exposing (Sub)

            type MyCmd msg
                = Foo msg

            type MySub msg
                = Bar msg

            x : MyCmd msg -> Cmd msg
            x c =
                command c

            y : MySub msg -> Sub msg
            y s =
                subscription s
            """

        inferAs : Maybe String -> String -> String -> Result TestError Type
        inferAs pkg moduleCode declName =
            getDeclTypeWithPackage pkg [] [] (Dict.singleton [ "Main" ] moduleCode) [ "Main" ] declName
    in
    Test.describe "effect module command/subscription magic"
        [ Test.test "command works in elm/* packages" <|
            \() ->
                inferAs (Just "elm/random") commandModule "x"
                    |> Result.map Type.toString
                    |> Expect.ok
        , Test.test "command works in elm-explorations/* packages" <|
            \() ->
                inferAs (Just "elm-explorations/test") commandModule "x"
                    |> Result.map Type.toString
                    |> Expect.ok
        , Test.test "command works in author program (Nothing)" <|
            \() ->
                inferAs Nothing commandModule "x"
                    |> Result.map Type.toString
                    |> Expect.ok
        , Test.test "command rejected in other packages" <|
            \() ->
                inferAs (Just "someone/else") commandModule "x"
                    |> Expect.err
        , Test.test "subscription works in elm/* packages" <|
            \() ->
                inferAs (Just "elm/time") subscriptionModule "x"
                    |> Result.map Type.toString
                    |> Expect.ok
        , Test.test "subscription rejected in other packages" <|
            \() ->
                inferAs (Just "someone/else") subscriptionModule "x"
                    |> Expect.err
        , Test.test "command and subscription can coexist (elm/http style)" <|
            \() ->
                inferAs (Just "elm/http") bothModule "x"
                    |> Result.map Type.toString
                    |> Expect.ok
        , Test.test "non-effect module cannot use command even when allowed" <|
            \() ->
                inferAs (Just "elm/random")
                    (String.ExtraExtra.multilineInput """
        module Main exposing (x)

        x : Int
        x =
            command
        """)
                    "x"
                    |> Expect.err
        , Test.test "command has the right type (MyCmd msg -> Cmd msg)" <|
            \() ->
                inferAs (Just "elm/random") commandModule "x"
                    |> Result.map Type.toString
                    |> Expect.equal (Ok "Main.MyCmd msg -> Platform.Cmd.Cmd msg")
        , Test.test "subscription has the right type (MySub msg -> Sub msg)" <|
            \() ->
                inferAs (Just "elm/time") subscriptionModule "x"
                    |> Result.map Type.toString
                    |> Expect.equal (Ok "Main.MySub msg -> Platform.Sub.Sub msg")
        ]



-- LAZY PROJECT (Project / getType)


lazyProjectFixture : Dict ModuleName String
lazyProjectFixture =
    Dict.fromList
        [ ( [ "A" ]
          , String.ExtraExtra.multilineInput """
        module A exposing (value)

        value : Int
        value =
            1
        """
          )
        , ( [ "B" ]
          , String.ExtraExtra.multilineInput """
        module B exposing (fromA)

        import A

        fromA : Int
        fromA =
            A.value
        """
          )
        , ( [ "Main" ]
          , String.ExtraExtra.multilineInput """
        module Main exposing (main)

        import B

        main : Int
        main =
            B.fromA
        """
          )
        , ( [ "Broken" ]
          , String.ExtraExtra.multilineInput """
        module Broken exposing (bad)

        bad : Int
        bad =
            "not an int"
        """
          )
        ]


{-| `Main` imports `B` which imports `A`; `Broken` isn't imported by anyone.
-}
lazyProjectFiles : Result TestError (Dict ModuleName File)
lazyProjectFiles =
    parseModules lazyProjectFixture


lazyProject : Result TestError Elm.TypeInference.Project
lazyProject =
    lazyProjectFiles
        |> Result.andThen
            (\files ->
                buildProject Nothing [] [] (Dict.values files)
            )


{-| Find a top-level function declaration's `Range` in parsed files.
-}
lazyDeclRange : Dict ModuleName File -> ModuleName -> String -> Maybe Range
lazyDeclRange files moduleName declName =
    Dict.get moduleName files
        |> Maybe.andThen
            (\file ->
                file.declarations
                    |> List.filterMap
                        (\(Node.Node range decl) ->
                            case decl of
                                Declaration.FunctionDeclaration fn ->
                                    let
                                        name : String
                                        name =
                                            fn.declaration |> Node.value |> .name |> Node.value
                                    in
                                    if name == declName then
                                        Just range

                                    else
                                        Nothing

                                _ ->
                                    Nothing
                        )
                    |> List.head
            )


withLazyProject : (Dict ModuleName File -> Elm.TypeInference.Project -> Expect.Expectation) -> Expect.Expectation
withLazyProject toExpectation =
    case ( lazyProjectFiles, lazyProject ) of
        ( Ok files, Ok proj ) ->
            toExpectation files proj

        ( Err err, _ ) ->
            Expect.fail ("Couldn't parse fixture: " ++ Debug.toString err)

        ( _, Err err ) ->
            Expect.fail ("Couldn't build project: " ++ Debug.toString err)


lazyGetType : Dict ModuleName File -> Elm.TypeInference.Project -> ModuleName -> String -> ( Result InferError Type, Elm.TypeInference.Project )
lazyGetType files proj moduleName declName =
    case lazyDeclRange files moduleName declName of
        Nothing ->
            ( Err
                { moduleName = moduleName
                , declarationNames = []
                , details = RangeNotFound
                }
            , proj
            )

        Just range ->
            Elm.TypeInference.getType moduleName range proj


lazyProjectSuite : Test
lazyProjectSuite =
    Test.describe "Lazy per-module inference (Project / getType)"
        [ Test.test "getType succeeds for a module whose closure type-checks, even though an unrelated module in the project fails to" <|
            \() ->
                withLazyProject
                    (\files proj ->
                        lazyGetType files proj [ "Main" ] "main"
                            |> Tuple.first
                            |> Expect.ok
                    )
        , Test.test "getType surfaces the target module's own error" <|
            \() ->
                withLazyProject
                    (\files proj ->
                        lazyGetType files proj [ "Broken" ] "bad"
                            |> Tuple.first
                            |> Expect.err
                    )
        , Test.test "getType on a module not in the project fails with ModuleNotFound" <|
            \() ->
                withLazyProject
                    (\_ proj ->
                        case Elm.TypeInference.getType [ "DoesNotExist" ] dummyRange proj |> Tuple.first of
                            Err error ->
                                Expect.equal error.details ModuleNotFound

                            Ok _ ->
                                Expect.fail "Expected an error"
                    )
        , Test.test "getType threads the updated Project: querying a leaf first doesn't prevent querying its importer next" <|
            \() ->
                withLazyProject
                    (\files proj0 ->
                        let
                            ( aResult, proj1 ) =
                                lazyGetType files proj0 [ "A" ] "value"

                            ( mainResult, _ ) =
                                lazyGetType files proj1 [ "Main" ] "main"
                        in
                        Expect.all
                            [ \() -> aResult |> Expect.ok
                            , \() -> mainResult |> Expect.ok
                            ]
                            ()
                    )
        , Test.test "querying the same module twice is idempotent" <|
            \() ->
                withLazyProject
                    (\files proj0 ->
                        let
                            ( firstResult, proj1 ) =
                                lazyGetType files proj0 [ "Main" ] "main"

                            ( secondResult, _ ) =
                                lazyGetType files proj1 [ "Main" ] "main"
                        in
                        Expect.all
                            [ \() -> firstResult |> Expect.ok
                            , \() -> secondResult |> Expect.ok
                            ]
                            ()
                    )
        , Test.test "querying every module of a project, in any order, yields the same set of successes/failures" <|
            \() ->
                case lazyProjectFiles of
                    Err err ->
                        Expect.fail ("Couldn't parse fixture: " ++ Debug.toString err)

                    Ok files ->
                        let
                            queryAllInOrder : List ( ModuleName, String ) -> ( List ( ModuleName, String ), List ( ModuleName, String ) )
                            queryAllInOrder decls =
                                case buildProject Nothing [] [] (Dict.values files) of
                                    Err _ ->
                                        ( [], [] )

                                    Ok proj0 ->
                                        decls
                                            |> List.foldl
                                                (\( moduleName, declName ) ( oks, errs, proj ) ->
                                                    case lazyGetType files proj moduleName declName of
                                                        ( Ok _, newProj ) ->
                                                            ( ( moduleName, declName ) :: oks, errs, newProj )

                                                        ( Err _, newProj ) ->
                                                            ( oks, ( moduleName, declName ) :: errs, newProj )
                                                )
                                                ( [], [], proj0 )
                                            |> (\( oks, errs, _ ) -> ( List.sort oks, List.sort errs ))

                            forwardOrder : List ( ModuleName, String )
                            forwardOrder =
                                [ ( [ "A" ], "value" ), ( [ "B" ], "fromA" ), ( [ "Main" ], "main" ), ( [ "Broken" ], "bad" ) ]
                        in
                        queryAllInOrder forwardOrder
                            |> Expect.equal (queryAllInOrder (List.reverse forwardOrder))
        , Test.test "addFile clears a stale error: fixing a broken module lets it succeed on the next getType call" <|
            \() ->
                withLazyProject
                    (\files proj0 ->
                        let
                            brokenSource : String
                            brokenSource =
                                """module Broken exposing (bad)

bad : Int
bad =
    1
"""
                        in
                        case parseModules (Dict.singleton [ "Broken" ] brokenSource) of
                            Err err ->
                                Expect.fail ("Couldn't parse replacement Broken: " ++ Debug.toString err)

                            Ok replacementFiles ->
                                case Dict.get [ "Broken" ] replacementFiles of
                                    Nothing ->
                                        Expect.fail "Couldn't find the parsed replacement Broken file"

                                    Just brokenFile ->
                                        let
                                            ( beforeResult, proj1 ) =
                                                lazyGetType files proj0 [ "Broken" ] "bad"
                                        in
                                        case Elm.TypeInference.addFile brokenFile proj1 of
                                            Err err ->
                                                Expect.fail ("addFile failed: " ++ Debug.toString err)

                                            Ok proj2 ->
                                                let
                                                    newFiles : Dict ModuleName File
                                                    newFiles =
                                                        Dict.insert [ "Broken" ] brokenFile files

                                                    ( afterResult, _ ) =
                                                        lazyGetType newFiles proj2 [ "Broken" ] "bad"
                                                in
                                                Expect.all
                                                    [ \() -> beforeResult |> Expect.err
                                                    , \() -> afterResult |> Expect.ok
                                                    ]
                                                    ()
                    )
        , Test.test "addFile invalidates importers: changing an imported module's exposed type flips its importer's result" <|
            \() ->
                withLazyProject
                    (\files proj0 ->
                        let
                            aSource : String
                            aSource =
                                """module A exposing (value)

value : String
value =
    "not an int"
"""
                        in
                        case parseModules (Dict.singleton [ "A" ] aSource) of
                            Err err ->
                                Expect.fail ("Couldn't parse replacement A: " ++ Debug.toString err)

                            Ok replacementFiles ->
                                case Dict.get [ "A" ] replacementFiles of
                                    Nothing ->
                                        Expect.fail "Couldn't find the parsed replacement A file"

                                    Just aFile ->
                                        let
                                            ( beforeResult, proj1 ) =
                                                lazyGetType files proj0 [ "Main" ] "main"
                                        in
                                        case Elm.TypeInference.addFile aFile proj1 of
                                            Err err ->
                                                Expect.fail ("addFile failed: " ++ Debug.toString err)

                                            Ok proj2 ->
                                                let
                                                    newFiles : Dict ModuleName File
                                                    newFiles =
                                                        Dict.insert [ "A" ] aFile files

                                                    ( afterResult, _ ) =
                                                        lazyGetType newFiles proj2 [ "Main" ] "main"
                                                in
                                                Expect.all
                                                    [ \() -> beforeResult |> Expect.ok
                                                    , \() -> afterResult |> Expect.err
                                                    ]
                                                    ()
                    )
        , Test.test "addFile invalidates importers: an imported module that starts failing doesn't leave its old exposed types behind" <|
            \() ->
                withLazyProject
                    (\files proj0 ->
                        let
                            aSource : String
                            aSource =
                                """module A exposing (value)

value : Int
value =
    "now broken"
"""
                        in
                        case parseModules (Dict.singleton [ "A" ] aSource) of
                            Err err ->
                                Expect.fail ("Couldn't parse replacement A: " ++ Debug.toString err)

                            Ok replacementFiles ->
                                case Dict.get [ "A" ] replacementFiles of
                                    Nothing ->
                                        Expect.fail "Couldn't find the parsed replacement A file"

                                    Just aFile ->
                                        let
                                            ( beforeResult, proj1 ) =
                                                lazyGetType files proj0 [ "B" ] "fromA"
                                        in
                                        case Elm.TypeInference.addFile aFile proj1 of
                                            Err err ->
                                                Expect.fail ("addFile failed: " ++ Debug.toString err)

                                            Ok proj2 ->
                                                let
                                                    newFiles : Dict ModuleName File
                                                    newFiles =
                                                        Dict.insert [ "A" ] aFile files

                                                    ( afterResult, _ ) =
                                                        lazyGetType newFiles proj2 [ "B" ] "fromA"
                                                in
                                                Expect.all
                                                    [ \() -> beforeResult |> Expect.ok
                                                    , \() -> afterResult |> Expect.err
                                                    ]
                                                    ()
                    )
        , Test.test "empty project accepts files via addFile" <|
            \() ->
                let
                    aSource : String
                    aSource =
                        """module A exposing (value)

value x =
    x
"""
                in
                case parseModules (Dict.singleton [ "A" ] aSource) of
                    Err err ->
                        Expect.fail ("Couldn't parse A: " ++ Debug.toString err)

                    Ok files ->
                        case Dict.get [ "A" ] files of
                            Nothing ->
                                Expect.fail "Couldn't find the parsed A file"

                            Just aFile ->
                                case Elm.TypeInference.addFile aFile Elm.TypeInference.empty of
                                    Err error ->
                                        Expect.fail ("Couldn't add file: " ++ Debug.toString error)

                                    Ok proj ->
                                        lazyGetType files proj [ "A" ] "value"
                                            |> Tuple.first
                                            |> Result.map Type.toString
                                            |> Expect.equal (Ok "a -> a")
        , Test.test "addFile fails with MissingModuleName for a file with an empty module name" <|
            \() ->
                withLazyProject
                    (\_ proj0 ->
                        case parseModules (Dict.singleton [ "A" ] "module A exposing (value)\n\nvalue : Int\nvalue =\n    1\n") of
                            Err err ->
                                Expect.fail ("Couldn't parse A: " ++ Debug.toString err)

                            Ok replacementFiles ->
                                case Dict.get [ "A" ] replacementFiles of
                                    Nothing ->
                                        Expect.fail "Couldn't find the parsed A file"

                                    Just aFile ->
                                        case Elm.TypeInference.addFile (withEmptyModuleName aFile) proj0 of
                                            Err error ->
                                                Expect.equal error ProjectError.MissingModuleName

                                            Ok _ ->
                                                Expect.fail "Expected an error"
                    )
        , Test.test "removeFile invalidates importers: removing an imported module breaks its importers on the next getType call" <|
            \() ->
                withLazyProject
                    (\files proj0 ->
                        let
                            ( beforeResult, proj1 ) =
                                lazyGetType files proj0 [ "Main" ] "main"

                            proj2 : Elm.TypeInference.Project
                            proj2 =
                                Elm.TypeInference.removeFile [ "A" ] proj1

                            ( afterResult, _ ) =
                                lazyGetType files proj2 [ "Main" ] "main"
                        in
                        Expect.all
                            [ \() -> beforeResult |> Expect.ok
                            , \() -> afterResult |> Expect.err
                            ]
                            ()
                    )
        , Test.test "removeFile is a no-op for a module that isn't in the project" <|
            \() ->
                withLazyProject
                    (\files proj0 ->
                        Elm.TypeInference.removeFile [ "DoesNotExist" ] proj0
                            |> (\proj -> lazyGetType files proj [ "Main" ] "main" |> Tuple.first)
                            |> Expect.ok
                    )
        , Test.test "addFile invalidates modules that were already pending on the newly-added name" <|
            \() ->
                let
                    needsCSource : String
                    needsCSource =
                        """module NeedsC exposing (result)

import C

result : Int
result =
    C.thing
"""
                in
                case parseModules (Dict.singleton [ "NeedsC" ] needsCSource) of
                    Err err ->
                        Expect.fail ("Couldn't parse fixture: " ++ Debug.toString err)

                    Ok needsCFiles ->
                        case buildProject Nothing [] [] (Dict.values needsCFiles) of
                            Err err ->
                                Expect.fail ("Couldn't build project: " ++ Debug.toString err)

                            Ok proj0 ->
                                let
                                    cSource : String
                                    cSource =
                                        """module C exposing (thing)

thing : Int
thing =
    42
"""
                                in
                                case parseModules (Dict.singleton [ "C" ] cSource) of
                                    Err err ->
                                        Expect.fail ("Couldn't parse C: " ++ Debug.toString err)

                                    Ok cFiles ->
                                        case Dict.get [ "C" ] cFiles of
                                            Nothing ->
                                                Expect.fail "Couldn't find the parsed C file"

                                            Just cFile ->
                                                let
                                                    ( beforeResult, proj1 ) =
                                                        lazyGetType needsCFiles proj0 [ "NeedsC" ] "result"
                                                in
                                                case Elm.TypeInference.addFile cFile proj1 of
                                                    Err err ->
                                                        Expect.fail ("addFile failed: " ++ Debug.toString err)

                                                    Ok proj2 ->
                                                        let
                                                            allFiles : Dict ModuleName File
                                                            allFiles =
                                                                Dict.union cFiles needsCFiles

                                                            ( afterResult, _ ) =
                                                                lazyGetType allFiles proj2 [ "NeedsC" ] "result"
                                                        in
                                                        Expect.all
                                                            [ \() -> beforeResult |> Expect.err
                                                            , \() -> afterResult |> Expect.ok
                                                            ]
                                                            ()
        , Test.test "getAllTypes agrees with per-range getType" <|
            \() ->
                withLazyProject
                    (\_ proj0 ->
                        case Elm.TypeInference.getAllTypes [ "Main" ] proj0 of
                            ( Err err, _ ) ->
                                Expect.fail ("getAllTypes failed: " ++ Debug.toString err)

                            ( Ok pairs, proj1 ) ->
                                let
                                    checkPair : ( Range, Type ) -> (() -> Expect.Expectation)
                                    checkPair ( range, bulkType ) =
                                        \() ->
                                            case Elm.TypeInference.getType [ "Main" ] range proj1 |> Tuple.first of
                                                Ok sparseType ->
                                                    Expect.equal (Type.toString sparseType) (Type.toString bulkType)

                                                Err err ->
                                                    Expect.fail ("sparse getType failed:\n  Range: " ++ Debug.toString range ++ "\n  Error: " ++ Debug.toString err ++ "\n  Expected: " ++ Type.toString bulkType)
                                in
                                Expect.all
                                    ((\() -> Expect.equal True (not (List.isEmpty pairs)))
                                        :: List.map checkPair pairs
                                    )
                                    ()
                    )
        , Test.test "getAllTypes on a missing module fails with ModuleNotFound" <|
            \() ->
                withLazyProject
                    (\_ proj ->
                        case Elm.TypeInference.getAllTypes [ "DoesNotExist" ] proj |> Tuple.first of
                            Err error ->
                                Expect.equal error.details ModuleNotFound

                            Ok _ ->
                                Expect.fail "Expected an error"
                    )
        ]


dummyRange : Range
dummyRange =
    { start = { row = 1, column = 1 }
    , end = { row = 1, column = 1 }
    }


withEmptyModuleName : File -> File
withEmptyModuleName file =
    let
        oldModule : Module.Module
        oldModule =
            Node.value file.moduleDefinition

        range : Range
        range =
            Node.range file.moduleDefinition

        emptyName : Node ModuleName
        emptyName =
            Node.empty []
    in
    { moduleDefinition =
        Node.Node range
            (case oldModule of
                Module.NormalModule data ->
                    Module.NormalModule
                        { moduleName = emptyName
                        , exposingList = data.exposingList
                        }

                Module.PortModule data ->
                    Module.PortModule
                        { moduleName = emptyName
                        , exposingList = data.exposingList
                        }

                Module.EffectModule data ->
                    Module.EffectModule
                        { moduleName = emptyName
                        , exposingList = data.exposingList
                        , command = data.command
                        , subscription = data.subscription
                        }
            )
    , imports = file.imports
    , declarations = file.declarations
    , comments = file.comments
    }
