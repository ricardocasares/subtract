module UI.Tooltip exposing
    ( Tooltip, Ready, NeedsTrigger, NeedsContent
    , new
    , trigger, content
    , top, bottom, left, right, inlineStart, inlineEnd
    , toHtml
    )

{-| A popup that displays information related to an element when the element receives keyboard focus or the mouse hovers over it.

A tooltip is built with `new`, given a `trigger` and its `content`, and rendered with `toHtml`:

    Tooltip.new
        |> Tooltip.trigger
            (Button.new
                |> Button.text "Hover"
                |> Button.outline
                |> Button.toHtml []
            )
        |> Tooltip.content [ text "Add to library" ]
        |> Tooltip.toHtml []

The trigger can be any element: a [`Button`](Button), a link, or a disabled button. The tooltip shows while the pointer is over the trigger or while keyboard focus is inside it, and hides again when they leave. It ignores the pointer itself, so it never gets in the way of a click. It is placed next to the trigger with CSS anchor positioning and moves to the opposite side when it doesn't fit, so there is no JavaScript, ports or component state. Hover is ignored on devices whose primary pointer can't hover, such as phones.

Like Base UI, the tooltip isn't linked to its trigger with `aria-describedby`, so give the trigger its own accessible name, such as a `Button.label` for an icon button. Unlike Base UI it can't be dismissed with Escape, because it has no state to close.

@docs Tooltip, Ready, NeedsTrigger, NeedsContent


# Constructor

@docs new


# Required

`toHtml` won't accept a tooltip until it has a `trigger` and then `content`.

@docs trigger, content


# Placement

The tooltip opens above the trigger, centered on it, 4px away. These change the side. When several are given, the last one wins. `left` and `right` are physical sides; `inlineStart` and `inlineEnd` follow the text direction, so they swap in a `dir="rtl"` container.

@docs top, bottom, left, right, inlineStart, inlineEnd


# Rendering

@docs toHtml

-}

import Html exposing (Attribute, Html)
import Html.Attributes exposing (attribute, class)


{-| A tooltip being built.

`status` is [`Ready`](#Ready) once the tooltip has a [`trigger`](#trigger) and [`content`](#content).

-}
type Tooltip status msg
    = Tooltip
        { trigger : Html msg
        , content : List (Html msg)
        , side : Side
        }


{-| The tooltip can be rendered.
-}
type Ready
    = Ready


{-| A tooltip that still needs a [`trigger`](#trigger).
-}
type NeedsTrigger
    = NeedsTrigger


{-| A tooltip that still needs its [`content`](#content).
-}
type NeedsContent
    = NeedsContent


type Side
    = Top
    | Bottom
    | Left
    | Right
    | InlineStart
    | InlineEnd



-- CONSTRUCTOR


{-| An empty tooltip. Give it a [`trigger`](#trigger) and then [`content`](#content) to make it renderable.
-}
new : Tooltip NeedsTrigger msg
new =
    Tooltip
        { trigger = Html.text ""
        , content = []
        , side = Top
        }



-- REQUIRED


{-| The element the tooltip describes, such as a button or a link. The tooltip shows while it is hovered or holds keyboard focus.
-}
trigger : Html msg -> Tooltip NeedsTrigger msg -> Tooltip NeedsContent msg
trigger html (Tooltip config) =
    Tooltip { config | trigger = html }


{-| What the tooltip says. The children sit in a row with a small gap, so text followed by a [`Kbd`](Kbd) shortcut lines up.
-}
content : List (Html msg) -> Tooltip NeedsContent msg -> Tooltip Ready msg
content children (Tooltip config) =
    Tooltip { config | content = children }



-- PLACEMENT


{-| Opens above the trigger, or below it when it doesn't fit above. This is the default.
-}
top : Tooltip status msg -> Tooltip status msg
top =
    side Top


{-| Opens below the trigger, or above it when it doesn't fit below.
-}
bottom : Tooltip status msg -> Tooltip status msg
bottom =
    side Bottom


{-| Opens to the left of the trigger, or to the right when it doesn't fit.
-}
left : Tooltip status msg -> Tooltip status msg
left =
    side Left


{-| Opens to the right of the trigger, or to the left when it doesn't fit.
-}
right : Tooltip status msg -> Tooltip status msg
right =
    side Right


{-| Opens on the side where text starts, the left in left-to-right text and the right in right-to-left text, or on the opposite side when it doesn't fit.
-}
inlineStart : Tooltip status msg -> Tooltip status msg
inlineStart =
    side InlineStart


{-| Opens on the side where text ends, the right in left-to-right text and the left in right-to-left text, or on the opposite side when it doesn't fit.
-}
inlineEnd : Tooltip status msg -> Tooltip status msg
inlineEnd =
    side InlineEnd


side : Side -> Tooltip status msg -> Tooltip status msg
side s (Tooltip config) =
    Tooltip { config | side = s }



-- RENDERING


{-| Renders the trigger with the tooltip next to it, with the given attributes on the tooltip after its own, so they can override them.

The trigger is wrapped in an `inline-flex` span that the tooltip is anchored to.

-}
toHtml : List (Attribute msg) -> Tooltip Ready msg -> Html msg
toHtml attrs (Tooltip config) =
    Html.span
        [ attribute "data-slot" "tooltip"
        , class "group/tooltip inline-flex w-fit"

        -- `anchor-scope` keeps both names local to this tooltip, so tooltips need no ids.
        , attribute "style" "anchor-name: --tooltip; anchor-scope: --tooltip, --tooltip-content"
        ]
        [ config.trigger
        , Html.div
            ([ attribute "role" "tooltip"
             , attribute "data-slot" "tooltip-content"
             , attribute "data-side" (sideName config.side)
             , attribute "style" ("position-anchor: --tooltip; anchor-name: --tooltip-content; " ++ placement config.side)

             -- `w-max` rather than shadcn's `w-fit`: a side tooltip's area ends at the
             -- viewport edge, so `w-fit` would wrap the text to fit there instead of
             -- flipping to the other side. `max-w-xs` still wraps long content.
             , class "fixed inset-auto isolate z-50 w-max max-w-xs bg-foreground text-background items-center gap-1.5 rounded-md px-3 py-1.5 text-xs has-data-[slot=kbd]:pr-1.5 **:data-[slot=kbd]:relative **:data-[slot=kbd]:isolate **:data-[slot=kbd]:z-50 **:data-[slot=kbd]:rounded-sm"
             , class (originClass config.side)
             , class (slideClass config.side)

             -- Not rendered while closed rather than invisible: a rendered tooltip
             -- would remember a side it flipped to while the page scrolled, and keep
             -- it after it fits again. `@starting-style` animates it in.
             , class "hidden group-hover/tooltip:inline-flex group-has-focus-visible/tooltip:inline-flex"
             , class "pointer-events-none opacity-0 scale-95 [translate:var(--tooltip-slide)]"
             , class "group-hover/tooltip:opacity-100 group-hover/tooltip:scale-100 group-hover/tooltip:[translate:none] group-hover/tooltip:starting:opacity-0 group-hover/tooltip:starting:scale-95 group-hover/tooltip:starting:[translate:var(--tooltip-slide)]"
             , class "group-has-focus-visible/tooltip:opacity-100 group-has-focus-visible/tooltip:scale-100 group-has-focus-visible/tooltip:[translate:none] group-has-focus-visible/tooltip:starting:opacity-0 group-has-focus-visible/tooltip:starting:scale-95 group-has-focus-visible/tooltip:starting:[translate:var(--tooltip-slide)]"
             , class "[transition:opacity_150ms,scale_150ms,translate_150ms,display_150ms_allow-discrete]"
             ]
                ++ attrs
            )
            config.content
        , arrow config.side
        ]



-- PLACEMENT
--
-- The tooltip is placed with CSS anchor positioning. `position-area` picks the side of
-- the trigger, centered on it, and the fallback flips it to the opposite side when it
-- would leave the viewport. The margin keeps it 4px off the trigger along the side
-- axis.


placement : Side -> String
placement s =
    let
        ( area, fallback, margin ) =
            case s of
                Top ->
                    ( "top", "flip-block", "0.25rem 0" )

                Bottom ->
                    ( "bottom", "flip-block", "0.25rem 0" )

                Left ->
                    ( "left", "flip-inline", "0 0.25rem" )

                Right ->
                    ( "right", "flip-inline", "0 0.25rem" )

                InlineStart ->
                    ( "self-inline-start", "flip-inline", "0 0.25rem" )

                InlineEnd ->
                    ( "self-inline-end", "flip-inline", "0 0.25rem" )
    in
    "position-area: " ++ area ++ "; position-try-fallbacks: " ++ fallback ++ "; margin: " ++ margin


{-| Grows out of the trigger's side, like Base UI's `--transform-origin`.
-}
originClass : Side -> String
originClass s =
    case s of
        Top ->
            "origin-bottom"

        Bottom ->
            "origin-top"

        Left ->
            "origin-right"

        Right ->
            "origin-left"

        InlineStart ->
            "origin-right rtl:origin-left"

        InlineEnd ->
            "origin-left rtl:origin-right"


{-| Slides 0.5rem towards the trigger on the way in and out, like shadcn's `slide-in-from-*-2`.
-}
slideClass : Side -> String
slideClass s =
    case s of
        Top ->
            "[--tooltip-slide:0_0.5rem]"

        Bottom ->
            "[--tooltip-slide:0_-0.5rem]"

        Left ->
            "[--tooltip-slide:0.5rem_0]"

        Right ->
            "[--tooltip-slide:-0.5rem_0]"

        InlineStart ->
            "[--tooltip-slide:0.5rem_0] rtl:[--tooltip-slide:-0.5rem_0]"

        InlineEnd ->
            "[--tooltip-slide:-0.5rem_0] rtl:[--tooltip-slide:0.5rem_0]"



-- ARROW
--
-- CSS can't tell a child of the tooltip which side a fallback flipped it to, so the
-- arrow is a sibling with its own box, anchored like the tooltip and flipping with it.
-- The box sits flush against the trigger and is twice as long as the distance from the
-- trigger to the center of shadcn's rotated square (2px inside the tooltip's edge, 1px
-- on the left and right), so the centered square lands in the same place on either
-- side. An inset on the far side, the tooltip's length less the box's, makes the box
-- need exactly the room the tooltip and its margins need, so it flips exactly when the
-- tooltip does. (Measuring the tooltip's edges with `anchor()` instead is off by the
-- page's scroll in Firefox.)


arrow : Side -> Html msg
arrow s =
    Html.span
        [ attribute "aria-hidden" "true"
        , attribute "data-slot" "tooltip-arrow"
        , attribute "style" ("position-anchor: --tooltip; " ++ arrowPlacement s)
        , class "fixed z-50"
        , class "hidden group-hover/tooltip:block group-has-focus-visible/tooltip:block"
        , class "pointer-events-none opacity-0 [translate:var(--tooltip-slide)]"
        , class "group-hover/tooltip:opacity-100 group-hover/tooltip:[translate:none] group-hover/tooltip:starting:opacity-0 group-hover/tooltip:starting:[translate:var(--tooltip-slide)]"
        , class "group-has-focus-visible/tooltip:opacity-100 group-has-focus-visible/tooltip:[translate:none] group-has-focus-visible/tooltip:starting:opacity-0 group-has-focus-visible/tooltip:starting:[translate:var(--tooltip-slide)]"
        , class "[transition:opacity_150ms,translate_150ms,display_150ms_allow-discrete]"
        , class (slideClass s)
        ]
        [ Html.span [ class "absolute top-1/2 left-1/2 size-2.5 -translate-1/2 rotate-45 rounded-[2px] bg-foreground" ] [] ]


arrowPlacement : Side -> String
arrowPlacement s =
    let
        vertical area far align =
            "position-area: " ++ area ++ "; position-try-fallbacks: flip-block; align-self: " ++ align ++ "; width: 1rem; height: 0.75rem; " ++ far ++ ": calc(anchor-size(--tooltip-content height) - 0.25rem)"

        horizontal area far justify =
            "position-area: " ++ area ++ "; position-try-fallbacks: flip-inline; justify-self: " ++ justify ++ "; width: 0.625rem; height: 1rem; " ++ far ++ ": calc(anchor-size(--tooltip-content width) - 0.125rem)"
    in
    case s of
        Top ->
            vertical "top" "top" "end"

        Bottom ->
            vertical "bottom" "bottom" "start"

        Left ->
            horizontal "left" "left" "right"

        Right ->
            horizontal "right" "right" "left"

        InlineStart ->
            horizontal "self-inline-start" "inset-inline-start" "self-end"

        InlineEnd ->
            horizontal "self-inline-end" "inset-inline-end" "self-start"


sideName : Side -> String
sideName s =
    case s of
        Top ->
            "top"

        Bottom ->
            "bottom"

        Left ->
            "left"

        Right ->
            "right"

        InlineStart ->
            "inline-start"

        InlineEnd ->
            "inline-end"
