module Diff exposing (Changes, lines)


type alias Changes =
    { added : List Int
    , deleted : List Int
    }


type Step
    = Keep
    | Add
    | Delete


lines : String -> String -> Changes
lines before after =
    let
        old =
            String.split "\n" before

        new =
            String.split "\n" after

        top =
            shared 0 old new

        bottom =
            shared 0 (List.reverse (List.drop top old)) (List.reverse (List.drop top new))

        middle all =
            List.take (List.length all - top - bottom) (List.drop top all)
    in
    List.foldl
        (\step ( line, changes ) ->
            case step of
                Keep ->
                    ( line + 1, changes )

                Add ->
                    ( line + 1, { changes | added = line :: changes.added } )

                Delete ->
                    ( line
                    , if List.head changes.deleted == Just line then
                        changes

                      else
                        { changes | deleted = line :: changes.deleted }
                    )
        )
        ( top + 1, { added = [], deleted = [] } )
        (steps (middle old) (middle new))
        |> (\( _, { added, deleted } ) -> { added = List.reverse added, deleted = List.reverse deleted })


shared : Int -> List String -> List String -> Int
shared count old new =
    case ( old, new ) of
        ( first :: rest, other :: others ) ->
            if first == other then
                shared (count + 1) rest others

            else
                count

        ( [], _ ) ->
            count

        ( _ :: _, [] ) ->
            count


steps : List String -> List String -> List Step
steps old new =
    let
        end =
            { kept = 0, path = [] }

        add cell =
            { cell | path = Add :: cell.path }

        delete cell =
            { cell | path = Delete :: cell.path }

        bottom =
            List.foldr (\_ ( cell, cells ) -> ( add cell, cell :: cells )) ( end, [] ) new

        above line ( first, rest ) =
            List.foldr
                (\( other, down, diagonal ) ( right, cells ) ->
                    ( if line == other then
                        { kept = diagonal.kept + 1, path = Keep :: diagonal.path }

                      else if down.kept >= right.kept then
                        delete down

                      else
                        add right
                    , right :: cells
                    )
                )
                ( delete (Maybe.withDefault first (List.head (List.reverse rest))), [] )
                (List.map3 (\other down diagonal -> ( other, down, diagonal )) new (first :: rest) rest)
    in
    (Tuple.first (List.foldr above bottom old)).path
