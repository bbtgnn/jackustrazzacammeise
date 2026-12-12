module NoLayerViolation exposing (rule)

{-| Forbid imports that break the architecture layering (imports-down only).

See `docs/ARCHITECTURE.md`.

-}

import Elm.Syntax.Import exposing (Import)
import Elm.Syntax.ModuleName exposing (ModuleName)
import Elm.Syntax.Node as Node exposing (Node)
import Review.Rule as Rule exposing (Error, Rule)


{-| Report imports that violate the locked layer map.

Only modules under `src/` are checked (test modules may import freely).

-}
rule : Rule
rule =
    Rule.newModuleRuleSchemaUsingContextCreator "NoLayerViolation" contextCreator
        |> Rule.withImportVisitor importVisitor
        |> Rule.fromModuleRuleSchema


type alias Context =
    { moduleName : ModuleName
    , isInSourceDirectories : Bool
    }


contextCreator : Rule.ContextCreator () Context
contextCreator =
    Rule.initContextCreator
        (\moduleName isInSourceDirectories () ->
            { moduleName = moduleName
            , isInSourceDirectories = isInSourceDirectories
            }
        )
        |> Rule.withModuleName
        |> Rule.withIsInSourceDirectories


importVisitor : Node Import -> Context -> ( List (Error {}), Context )
importVisitor node context =
    if not context.isInSourceDirectories then
        ( [], context )

    else
        let
            importedName : ModuleName
            importedName =
                Node.value (Node.value node).moduleName
        in
        case forbiddenReason context.moduleName importedName of
            Just reason ->
                ( [ Rule.error
                        { message = "Forbidden cross-layer import"
                        , details =
                            [ reason
                            , "Layers (imports-down): Main → App → Page → Online → Fx/Copy/Ui → Domain; Settings and Ports are leaves."
                            , "See docs/ARCHITECTURE.md."
                            ]
                        }
                        (Node.range node)
                  ]
                , context
                )

            Nothing ->
                ( [], context )


{-| Return a human reason when `importer` must not import `imported`.
-}
forbiddenReason : ModuleName -> ModuleName -> Maybe String
forbiddenReason importer imported =
    let
        fromLayer : Layer
        fromLayer =
            classify importer

        toLayer : Layer
        toLayer =
            classify imported
    in
    if canImport fromLayer toLayer then
        Nothing

    else
        Just
            (moduleNameToString importer
                ++ " ("
                ++ layerLabel fromLayer
                ++ ") must not import "
                ++ moduleNameToString imported
                ++ " ("
                ++ layerLabel toLayer
                ++ ")."
            )



-- LAYER MODEL


type Layer
    = Main
    | App
    | Page
    | Online
    | Presentation
    | Domain
    | Leaf
    | External


classify : ModuleName -> Layer
classify name =
    case name of
        [ "Main" ] ->
            Main

        "App" :: _ ->
            App

        "Page" :: _ ->
            Page

        "Online" :: _ ->
            Online

        [ "Fx" ] ->
            Presentation

        "Fx" :: _ ->
            Presentation

        "Copy" :: _ ->
            Presentation

        "Ui" :: _ ->
            Presentation

        "Domain" :: _ ->
            Domain

        [ "Settings" ] ->
            Leaf

        [ "Ports" ] ->
            Leaf

        _ ->
            External


{-| Who may import whom.

Same layer is allowed (except there is only one Main). External (packages)
may always be imported. Leaves (`Settings`, `Ports`) may be imported by Main,
App, Page, Online, and Presentation — not by Domain. Leaves themselves may
only import External (and each other).

-}
canImport : Layer -> Layer -> Bool
canImport from to =
    case to of
        External ->
            True

        Leaf ->
            case from of
                Main ->
                    True

                App ->
                    True

                Page ->
                    True

                Online ->
                    True

                Presentation ->
                    True

                Leaf ->
                    True

                Domain ->
                    False

                External ->
                    True

        _ ->
            case from of
                External ->
                    True

                Leaf ->
                    False

                Main ->
                    layerRank to < layerRank Main

                App ->
                    to == App || layerRank to < layerRank App

                Page ->
                    to == Page || layerRank to < layerRank Page

                Online ->
                    to == Online || layerRank to < layerRank Online

                Presentation ->
                    to == Presentation || layerRank to < layerRank Presentation

                Domain ->
                    to == Domain


layerRank : Layer -> Int
layerRank layer =
    case layer of
        Main ->
            6

        App ->
            5

        Page ->
            4

        Online ->
            3

        Presentation ->
            2

        Domain ->
            1

        Leaf ->
            0

        External ->
            -1


layerLabel : Layer -> String
layerLabel layer =
    case layer of
        Main ->
            "Main"

        App ->
            "App"

        Page ->
            "Page"

        Online ->
            "Online"

        Presentation ->
            "Fx/Copy/Ui"

        Domain ->
            "Domain"

        Leaf ->
            "Settings/Ports"

        External ->
            "package"


moduleNameToString : ModuleName -> String
moduleNameToString name =
    String.join "." name
