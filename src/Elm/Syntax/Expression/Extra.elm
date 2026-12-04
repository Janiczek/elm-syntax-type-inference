module Elm.Syntax.Expression.Extra exposing (functionName, referencedNames)

import Elm.Syntax.Expression exposing (Expression(..), Function, LetDeclaration(..))
import Elm.Syntax.ModuleName exposing (ModuleName)
import Elm.Syntax.Node as Node exposing (Node(..))
import Elm.Syntax.Pattern.Extra
import Elm.TypeInference.Type exposing (VarName)
import Set exposing (Set)


functionName : Function -> String
functionName function =
    function.declaration
        |> Node.value
        |> .name
        |> Node.value


{-| Collects value names (not patterns).
Useful for binding-group SCC logic later.
-}
referencedNames : Node Expression -> List ( Maybe ModuleName, VarName )
referencedNames expression =
    referencedNamesIn Set.empty [ expression ] []


{-| Like `referencedNames`, but excludes unqualified names bound by an enclosing
lambda, pattern or nested `let`.

This is important for binding-group logic: a locally shadowed name must not
create a dependency on outer declaration of the same name.

-}
referencedNamesIn : Set VarName -> List (Node Expression) -> List ( Maybe ModuleName, VarName ) -> List ( Maybe ModuleName, VarName )
referencedNamesIn bound toVisit acc =
    case toVisit of
        [] ->
            acc

        (Node _ expression) :: rest ->
            case expression of
                FunctionOrValue moduleName varName ->
                    case moduleName of
                        [] ->
                            if Set.member varName bound then
                                referencedNamesIn bound rest acc

                            else
                                referencedNamesIn bound rest (( Nothing, varName ) :: acc)

                        _ :: _ ->
                            referencedNamesIn bound rest (( Just moduleName, varName ) :: acc)

                PrefixOperator operator ->
                    referencedNamesIn bound rest (( Nothing, operator ) :: acc)

                OperatorApplication operator _ e1 e2 ->
                    referencedNamesIn bound (e1 :: e2 :: rest) (( Nothing, operator ) :: acc)

                Application nodes ->
                    referencedNamesIn bound (nodes ++ rest) acc

                IfBlock e1 e2 e3 ->
                    referencedNamesIn bound (e1 :: e2 :: e3 :: rest) acc

                Negation e1 ->
                    referencedNamesIn bound (e1 :: rest) acc

                TupledExpression nodes ->
                    referencedNamesIn bound (nodes ++ rest) acc

                ParenthesizedExpression e1 ->
                    referencedNamesIn bound (e1 :: rest) acc

                LetExpression letBlock ->
                    let
                        nestedBound : Set VarName
                        nestedBound =
                            letBlock.declarations
                                |> List.foldl
                                    (\(Node.Node _ declaration) subAcc ->
                                        case declaration of
                                            LetFunction fn ->
                                                Set.insert (functionName fn) subAcc

                                            LetDestructuring patternNode _ ->
                                                Elm.Syntax.Pattern.Extra.insertVarNamesIntoSet patternNode subAcc
                                    )
                                    bound

                        declRefs : Node LetDeclaration -> List ( Maybe ModuleName, VarName ) -> List ( Maybe ModuleName, VarName )
                        declRefs (Node _ declNode) subAcc =
                            case declNode of
                                LetFunction fn ->
                                    let
                                        (Node _ decl) =
                                            fn.declaration

                                        nestedBoundIncludingArgumentNames : Set VarName
                                        nestedBoundIncludingArgumentNames =
                                            List.foldl Elm.Syntax.Pattern.Extra.insertVarNamesIntoSet nestedBound decl.arguments
                                    in
                                    referencedNamesIn nestedBoundIncludingArgumentNames [ decl.expression ] subAcc

                                LetDestructuring _ e1 ->
                                    referencedNamesIn nestedBound [ e1 ] subAcc
                    in
                    referencedNamesIn bound
                        rest
                        (List.foldl
                            declRefs
                            (referencedNamesIn nestedBound [ letBlock.expression ] acc)
                            letBlock.declarations
                        )

                CaseExpression caseBlock ->
                    referencedNamesIn bound
                        (caseBlock.expression :: rest)
                        (List.foldl
                            (\( pattern, body ) subAcc ->
                                referencedNamesIn
                                    (Elm.Syntax.Pattern.Extra.insertVarNamesIntoSet pattern bound)
                                    [ body ]
                                    subAcc
                            )
                            acc
                            caseBlock.cases
                        )

                LambdaExpression lambda ->
                    let
                        boundIncludingArgumentNames : Set String
                        boundIncludingArgumentNames =
                            lambda.args
                                |> List.foldl Elm.Syntax.Pattern.Extra.insertVarNamesIntoSet bound
                    in
                    referencedNamesIn bound
                        rest
                        (referencedNamesIn boundIncludingArgumentNames [ lambda.expression ] acc)

                RecordExpr setters ->
                    referencedNamesIn bound
                        (List.foldl
                            (\(Node.Node _ ( _, value )) toVisit_ -> value :: toVisit_)
                            rest
                            setters
                        )
                        acc

                RecordUpdateExpression recordVarNode setters ->
                    referencedNamesIn
                        bound
                        (List.foldl
                            (\(Node.Node _ ( _, value )) toVisit_ -> value :: toVisit_)
                            rest
                            setters
                        )
                        (( Nothing, Node.value recordVarNode ) :: acc)

                ListExpr nodes ->
                    referencedNamesIn bound (nodes ++ rest) acc

                RecordAccess recordNode _ ->
                    referencedNamesIn bound (recordNode :: rest) acc

                RecordAccessFunction _ ->
                    referencedNamesIn bound rest acc

                GLSLExpression _ ->
                    referencedNamesIn bound rest acc

                UnitExpr ->
                    referencedNamesIn bound rest acc

                Integer _ ->
                    referencedNamesIn bound rest acc

                Hex _ ->
                    referencedNamesIn bound rest acc

                Floatable _ ->
                    referencedNamesIn bound rest acc

                Literal _ ->
                    referencedNamesIn bound rest acc

                CharLiteral _ ->
                    referencedNamesIn bound rest acc

                Operator _ ->
                    referencedNamesIn bound rest acc
