module Elm.Syntax.Expression.Extra exposing (functionName, referencedNames)

import Elm.Syntax.Expression exposing (Expression(..), Function, LetDeclaration(..))
import Elm.Syntax.ModuleName exposing (ModuleName)
import Elm.Syntax.Node as Node exposing (Node(..))
import Elm.Syntax.Pattern.Extra
import Elm.TypeInference.Type exposing (VarName)
import List.ExtraExtra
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
    referencedNamesIn Set.empty expression


{-| Like `referencedNames`, but excludes unqualified names bound by an enclosing
lambda, pattern or nested `let`.

This is important for binding-group logic: a locally shadowed name must not
create a dependency on outer declaration of the same name.

-}
referencedNamesIn : Set VarName -> Node Expression -> List ( Maybe ModuleName, VarName )
referencedNamesIn bound (Node _ expression) =
    case expression of
        FunctionOrValue moduleName varName ->
            case moduleName of
                [] ->
                    if Set.member varName bound then
                        []

                    else
                        [ ( Nothing, varName ) ]

                _ :: _ ->
                    [ ( Just moduleName, varName ) ]

        PrefixOperator operator ->
            [ ( Nothing, operator ) ]

        OperatorApplication operator _ e1 e2 ->
            ( Nothing, operator )
                :: referencedNamesIn bound e1
                ++ referencedNamesIn bound e2

        Application nodes ->
            List.ExtraExtra.fastConcatMap (referencedNamesIn bound) nodes

        IfBlock e1 e2 e3 ->
            referencedNamesIn bound e1
                ++ referencedNamesIn bound e2
                ++ referencedNamesIn bound e3

        Negation e1 ->
            referencedNamesIn bound e1

        TupledExpression nodes ->
            List.ExtraExtra.fastConcatMap (referencedNamesIn bound) nodes

        ParenthesizedExpression e1 ->
            referencedNamesIn bound e1

        LetExpression letBlock ->
            let
                nestedBound : Set VarName
                nestedBound =
                    letBlock.declarations
                        |> List.foldl
                            (\(Node.Node _ declaration) acc ->
                                case declaration of
                                    LetFunction fn ->
                                        Set.insert (functionName fn) acc

                                    LetDestructuring patternNode _ ->
                                        Elm.Syntax.Pattern.Extra.insertVarNamesIntoSet patternNode acc
                            )
                            bound

                declRefs : Node LetDeclaration -> List ( Maybe ModuleName, VarName )
                declRefs (Node _ declNode) =
                    case declNode of
                        LetFunction fn ->
                            let
                                nestedBoundIncludingArgumentNames : Set VarName
                                nestedBoundIncludingArgumentNames =
                                    (Node.value fn.declaration).arguments
                                        |> List.foldl Elm.Syntax.Pattern.Extra.insertVarNamesIntoSet nestedBound
                            in
                            referencedNamesIn nestedBoundIncludingArgumentNames (Node.value fn.declaration).expression

                        LetDestructuring _ e1 ->
                            referencedNamesIn nestedBound e1
            in
            List.ExtraExtra.fastConcatMap declRefs letBlock.declarations ++ referencedNamesIn nestedBound letBlock.expression

        CaseExpression caseBlock ->
            referencedNamesIn bound caseBlock.expression
                ++ List.ExtraExtra.fastConcatMap
                    (\( pattern, body ) ->
                        referencedNamesIn
                            (Elm.Syntax.Pattern.Extra.insertVarNamesIntoSet pattern bound)
                            body
                    )
                    caseBlock.cases

        LambdaExpression lambda ->
            let
                boundIncludingArgumentNames : Set String
                boundIncludingArgumentNames =
                    lambda.args
                        |> List.foldl Elm.Syntax.Pattern.Extra.insertVarNamesIntoSet bound
            in
            referencedNamesIn boundIncludingArgumentNames lambda.expression

        RecordExpr setters ->
            setters |> List.ExtraExtra.fastConcatMap (\(Node.Node _ ( _, value )) -> referencedNamesIn bound value)

        ListExpr nodes ->
            List.ExtraExtra.fastConcatMap (\el -> referencedNamesIn bound el) nodes

        RecordAccess recordNode _ ->
            referencedNamesIn bound recordNode

        RecordAccessFunction _ ->
            []

        RecordUpdateExpression recordVarNode setters ->
            ( Nothing, Node.value recordVarNode )
                :: (setters |> List.ExtraExtra.fastConcatMap (\(Node.Node _ ( _, value )) -> referencedNamesIn bound value))

        GLSLExpression _ ->
            []

        UnitExpr ->
            []

        Integer _ ->
            []

        Hex _ ->
            []

        Floatable _ ->
            []

        Literal _ ->
            []

        CharLiteral _ ->
            []

        Operator _ ->
            []
