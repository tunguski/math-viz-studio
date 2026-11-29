module Viz.TorusKnot exposing (viz)

{-| **Torus knot** — the `(p, q)` knot that winds `p` times around a torus's axis and `q` times
through its hole, a space curve from knot theory. It is traced in 3-D, then rotated and projected (the
yaw spins with the animation clock). `(2, 3)` is the trefoil. Self-contained: model, render and
controls live here.
-}

import Color
import Draw exposing (Vec3)
import Form
import Html exposing (Html)
import Svg exposing (Svg)
import Value
import Viz exposing (Viz)


type alias Model =
    { p : Int
    , q : Int
    , samples : Int
    , yaw : Float
    , pitch : Float
    , stroke : String
    }


viz : Viz
viz =
    { kind = "knot"
    , name = "Torus knot"
    , description = "A (p, q) knot wound on a torus — the (2, 3) is a trefoil."
    , about = "A torus knot winds around a doughnut's tube p times while looping q times through its hole; when p and q share no common factor the result is a genuine knot. The simplest, the (2, 3) knot, is the trefoil — the most basic knot that cannot be untangled into a plain loop.\n\nKnot theory — classifying how a closed loop can be tangled in space — grew from Lord Kelvin's 1860s idea that atoms were knotted vortices. The atomic theory was wrong, but the mathematics flourished and is now central to topology, with surprising applications to DNA, polymers and quantum field theory."
    , starter = toSource default
    , movable = True
    , render = \source -> Result.map prepare (decode source)
    , controls = controls
    }


default : Model
default =
    { p = 2, q = 3, samples = 900, yaw = 0.5, pitch = 0.5, stroke = "#fca5f1" }



-- DECODE / PRINT ----------------------------------------------------------------------------------


modelCodec : Value.ValueCodec Model
modelCodec =
    derive Value.ValueCodec Model


decode : String -> Result String Model
decode =
    Value.decodeScene modelCodec


toSource : Model -> String
toSource =
    Value.printScene "knot" modelCodec


-- RENDER ------------------------------------------------------------------------------------------


{-| Compute and centre the knot curve **once**, returning a drawer that only rotates, projects and
stringifies per frame (so the spin never recomputes the curve). -}
prepare : Model -> (String -> Float -> Svg msg)
prepare d =
    let
        path3 =
            curve d

        c =
            Draw.centroid path3

        centered =
            List.map (\v -> { x = v.x - c.x, y = v.y - c.y, z = v.z - c.z }) path3
    in
    \mode phase -> draw d centered mode phase


draw : Model -> List Vec3 -> String -> Float -> Svg msg
draw d centered mode phase =
    let
        proj =
            List.map (Draw.rotate2 (d.yaw + phase) d.pitch) centered

        ( cx, cy, scale ) =
            Draw.fitTransform proj

        screen ( x, y ) =
            ( (x - cx) * scale, -(y - cy) * scale )
    in
    Draw.stage [ Draw.curve "2" (Color.resolve mode d.stroke) phase (List.map screen proj) ]


{-| The (p, q) torus knot as a closed space curve. -}
curve : Model -> List Vec3
curve d =
    let
        samples =
            clamp 50 4000 d.samples

        point i =
            let
                t =
                    2 * pi * toFloat i / toFloat samples

                r =
                    cos (toFloat d.q * t) + 2
            in
            { x = r * cos (toFloat d.p * t)
            , y = r * sin (toFloat d.p * t)
            , z = -sin (toFloat d.q * t)
            }
    in
    List.map point (List.range 0 samples)



-- CONTROLS ----------------------------------------------------------------------------------------


controls : String -> Html String
controls source =
    case decode source of
        Err e ->
            Form.note ("This file isn't a torus knot yet — " ++ e)

        Ok d ->
            Form.controls
                [ Form.group "Knot"
                    [ Form.intSliderField #p toSource d "p (around)" 1 9 1
                    , Form.intSliderField #q toSource d "q (through)" 1 9 1
                    , Form.intSliderField #samples toSource d "samples" 200 2000 50
                    ]
                , Form.group "View"
                    [ Form.sliderField #pitch toSource d "pitch" 0 6.2832 0.01
                    , Form.colorField #stroke toSource d "stroke"
                    ]
                , Form.group "Presets"
                    [ Form.presets
                        [ Form.preset "Trefoil 2·3" (toSource { d | p = 2, q = 3 })
                        , Form.preset "3·2" (toSource { d | p = 3, q = 2 })
                        , Form.preset "2·5" (toSource { d | p = 2, q = 5 })
                        , Form.preset "3·4" (toSource { d | p = 3, q = 4 })
                        , Form.preset "Cinquefoil 2·7" (toSource { d | p = 2, q = 7 })
                        , Form.preset "5·3" (toSource { d | p = 5, q = 3 })
                        , Form.preset "4·5" (toSource { d | p = 4, q = 5 })
                        ]
                    ]
                , Form.hint "The knot spins while it animates (yaw is the clock)."
                ]
