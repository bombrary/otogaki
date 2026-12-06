module Data.ChordSheet exposing
    ( Block
    , ParseError
    , applyToProjectPreservingIds
    , parse
    , toChordText
    , toSections
    , toSheetText
    )

{-| コード譜テキスト（空行区切り＋任意タイトル行＋`|` 小節区切り）をパースして、
Section 列とコードトラックのテキストに変換する。

入力フォーマットの例:

    intro
    FM7 | G7/F | Em7/F | Am/F |
    FM7 | G7/F | Em7/F | Am/F |

    A
    Fmaj7 | G7/F | Em7 | Am7 |

パース仕様はこのモジュールの doc コメントが情報源。詳細は各関数を参照。

-}

import Data.ChordTrack exposing (ChordTrack)
import Data.Key exposing (Key)
import Data.Meter exposing (Meter)
import Data.Project exposing (Project)
import Data.Section exposing (Section)
import Dict
import Set


type alias Block =
    { title : Maybe String
    , bars : List String
    , startLine : Int
    }


type alias ParseError =
    { line : Int, message : String }


type LineKind
    = LineBar String
    | LineText String


type alias ClassifiedLine =
    { lineNo : Int, kind : LineKind }


type Line
    = Separator
    | Ignored
    | Content ClassifiedLine


normalizeBarChars : String -> String
normalizeBarChars =
    String.replace "┃" "|"
        >> String.replace "│" "|"
        >> String.replace "｜" "|"


stripLineComment : String -> String
stripLineComment line =
    case String.indexes "//" line of
        idx :: _ ->
            String.left idx line

        [] ->
            line


lineOf : Int -> String -> Line
lineOf lineNo rawLine =
    if String.trim rawLine == "" then
        Separator

    else
        let
            content =
                stripLineComment rawLine |> String.trim |> normalizeBarChars
        in
        if content == "" then
            Ignored

        else if String.contains "|" content then
            Content { lineNo = lineNo, kind = LineBar content }

        else
            Content { lineNo = lineNo, kind = LineText content }


groupBlocks : List Line -> List (List ClassifiedLine)
groupBlocks lines =
    let
        step line ( current, acc ) =
            case line of
                Separator ->
                    if List.isEmpty current then
                        ( [], acc )

                    else
                        ( [], acc ++ [ List.reverse current ] )

                Ignored ->
                    ( current, acc )

                Content cl ->
                    ( cl :: current, acc )

        ( lastCurrent, doneBlocks ) =
            List.foldl step ( [], [] ) lines
    in
    if List.isEmpty lastCurrent then
        doneBlocks

    else
        doneBlocks ++ [ List.reverse lastCurrent ]


findNonBar : List ClassifiedLine -> Maybe ClassifiedLine
findNonBar lines =
    lines
        |> List.filter
            (\l ->
                case l.kind of
                    LineText _ ->
                        True

                    LineBar _ ->
                        False
            )
        |> List.head


barsOfContent : String -> List String
barsOfContent content =
    let
        dropFirstIfBlank chunks =
            case chunks of
                first :: rest ->
                    if String.trim first == "" then
                        rest

                    else
                        chunks

                [] ->
                    []

        dropLastIfBlank chunks =
            chunks |> List.reverse |> dropFirstIfBlank |> List.reverse
    in
    String.split "|" content
        |> dropFirstIfBlank
        |> dropLastIfBlank
        |> List.map String.trim


barsOfLine : ClassifiedLine -> List String
barsOfLine l =
    case l.kind of
        LineBar content ->
            barsOfContent content

        LineText _ ->
            []


buildBlock : List ClassifiedLine -> Result ParseError Block
buildBlock lines =
    case lines of
        [] ->
            Err { line = 0, message = "空のブロックです" }

        first :: rest ->
            case findNonBar rest of
                Just badLine ->
                    Err { line = badLine.lineNo, message = "小節区切り | のない行です" }

                Nothing ->
                    let
                        ( title, ownBars ) =
                            case first.kind of
                                LineText t ->
                                    ( Just t, [] )

                                LineBar b ->
                                    ( Nothing, barsOfContent b )

                        bars =
                            ownBars ++ (rest |> List.concatMap barsOfLine)
                    in
                    if List.isEmpty bars then
                        Err { line = first.lineNo, message = "小節（| 区切り）を含まないブロックです" }

                    else
                        Ok { title = title, bars = bars, startLine = first.lineNo }


combineResults : List (Result e a) -> Result e (List a)
combineResults results =
    List.foldl
        (\r acc -> Result.andThen (\accList -> Result.map (\v -> accList ++ [ v ]) r) acc)
        (Ok [])
        results


parse : String -> Result ParseError (List Block)
parse raw =
    let
        normalizedNewlines =
            raw
                |> String.replace "\u{000D}\n" "\n"
                |> String.replace "\u{000D}" "\n"

        lines =
            String.split "\n" normalizedNewlines
                |> List.indexedMap (\i l -> lineOf (i + 1) l)

        blocks =
            groupBlocks lines
    in
    if List.isEmpty blocks then
        Err { line = 1, message = "コード譜が空です" }

    else
        blocks |> List.map buildBlock |> combineResults


toSections : { firstId : Int, key : Key, meter : Meter } -> List Block -> List Section
toSections cfg blocks =
    List.indexedMap
        (\i b ->
            { id = cfg.firstId + i
            , name = Maybe.withDefault ("セクション " ++ String.fromInt (i + 1)) b.title
            , lengthBars = List.length b.bars
            , memo = ""
            , key = cfg.key
            , meter = cfg.meter
            }
        )
        blocks


toChordText : List Block -> String
toChordText blocks =
    blocks
        |> List.map (\b -> String.join " | " b.bars)
        |> String.join " |\n"


{-| 現在のセクション列とコードトラックから、`parse` が受け付けるテキストを組み立てる（`toChordText` の逆方向）。

小節は生の文字列をそのまま使う（コメントや @NAME も保存される）。各セクションは名前の行と、
小節を縦棒で並べた1行（行末に常に縦棒を付ける）の組で構成する。行頭の縦棒は先頭小節が空のときだけ
付ける（parse 側が行頭・行末の空チャンクをそれぞれ1つ落とす仕様に合わせ、空小節を往復で失わないようにするため）。

既知の制限: 小節内コメントは同じ行の後続小節ごと消えうる。セクション合計を超えるオーバーフロー小節は
出力に含まれず、書き戻すと失われる。

-}
toSheetText : List Section -> ChordTrack -> String
toSheetText sections track =
    let
        rawBars =
            String.split "|" track.text |> List.map String.trim

        totalBars =
            List.foldl (\s acc -> acc + s.lengthBars) 0 sections

        paddedBars =
            rawBars ++ List.repeat (Basics.max 0 (totalBars - List.length rawBars)) ""

        barsLine bars =
            let
                leading =
                    if (List.head bars |> Maybe.withDefault "") == "" then
                        "| "

                    else
                        ""
            in
            leading ++ String.join " | " bars ++ " |"

        step s ( offset, acc ) =
            let
                bars =
                    paddedBars |> List.drop offset |> List.take s.lengthBars
            in
            ( offset + s.lengthBars, acc ++ [ s.name ++ "\n" ++ barsLine bars ] )
    in
    List.foldl step ( 0, [] ) sections
        |> Tuple.second
        |> String.join "\n\n"


{-| ブロック列をプロジェクトへ反映する。既存セクションの id / key / meter / memo を引き継いで
ID を安定させる（テキスト入力のたびに呼ばれるため、毎回振り直すと選択状態が崩れる）。

ブロックと既存セクションの対応は 2 段で取る。

1.  名前: title があるブロックは、まだ使っていない既存セクションのうち name が同じ最初のものに対応させる。
2.  位置: 1 で対応が付かなかったブロック i は、既存 sections の i 番目がまだ使われていなければそれに対応させる
    （名前を書き換え中のキーストローク途中でも id が揺れないように。無題ブロックもここ）。

どちらにも当たらないブロックは新規セクション（`nextId` から順に ID を振る）。対応が付いたものは id/key/meter/memo を
保ち、name（title があればそれ、なければ「セクション N」）と lengthBars だけ上書きする。既存セクションに対応するブロックが
無ければそのセクションは消える。

ノートはセクションごと新しい位置へ付いてこさせ（`Data.Project.realignNotesToSections`）、参考オーディオの
offsetMs は、同じ id のセクションのうち新しい並びで最初に開始 tick が変わったものの差分だけ
`insertBars` と同じ向きにずらす。

-}
applyToProjectPreservingIds : List Block -> Project -> Project
applyToProjectPreservingIds blocks project =
    let
        indexedBlocks =
            List.indexedMap Tuple.pair blocks

        -- 1. 名前で対応
        ( usedByName, matchedByName ) =
            indexedBlocks
                |> List.foldl
                    (\( i, b ) ( used, matched ) ->
                        case b.title of
                            Just t ->
                                case List.filter (\s -> s.name == t && not (Set.member s.id used)) project.sections |> List.head of
                                    Just existing ->
                                        ( Set.insert existing.id used, Dict.insert i existing matched )

                                    Nothing ->
                                        ( used, matched )

                            Nothing ->
                                ( used, matched )
                    )
                    ( Set.empty, Dict.empty )

        sectionAt i =
            project.sections |> List.drop i |> List.head

        nameOf i b =
            Maybe.withDefault ("セクション " ++ String.fromInt (i + 1)) b.title

        -- 2. 位置でフォールバック、3. 新規
        ( _, newIdCount, sectionsRev ) =
            indexedBlocks
                |> List.foldl
                    (\( i, b ) ( used, newCount, acc ) ->
                        let
                            name =
                                nameOf i b

                            lengthBars =
                                List.length b.bars
                        in
                        case Dict.get i matchedByName of
                            Just existing ->
                                ( used, newCount, { existing | name = name, lengthBars = lengthBars } :: acc )

                            Nothing ->
                                case sectionAt i of
                                    Just existing ->
                                        if Set.member existing.id used then
                                            ( used
                                            , newCount + 1
                                            , newSection (project.nextId + newCount) name lengthBars :: acc
                                            )

                                        else
                                            ( Set.insert existing.id used
                                            , newCount
                                            , { existing | name = name, lengthBars = lengthBars } :: acc
                                            )

                                    Nothing ->
                                        ( used
                                        , newCount + 1
                                        , newSection (project.nextId + newCount) name lengthBars :: acc
                                        )
                    )
                    ( usedByName, 0, [] )

        newSections =
            List.reverse sectionsRev

        oldPlacements =
            Data.Project.sectionPlacements project.sections

        newPlacements =
            Data.Project.sectionPlacements newSections

        firstShiftDelta =
            newSections
                |> List.filterMap
                    (\s ->
                        case ( Dict.get s.id oldPlacements, Dict.get s.id newPlacements ) of
                            ( Just o, Just n ) ->
                                if o.startTicks /= n.startTicks then
                                    Just (n.startTicks - o.startTicks)

                                else
                                    Nothing

                            _ ->
                                Nothing
                    )
                |> List.head

        realigned =
            Data.Project.realignNotesToSections newSections project

        ct =
            realigned.chordTrack

        ra =
            realigned.referenceAudio

        newReferenceAudio =
            case firstShiftDelta of
                Just delta ->
                    { ra | offsetMs = ra.offsetMs - round (Data.Project.ticksToMs project.bpm delta) }

                Nothing ->
                    ra
    in
    { realigned
        | chordTrack = { ct | text = toChordText blocks }
        , nextId = project.nextId + newIdCount
        , referenceAudio = newReferenceAudio
    }


newSection : Int -> String -> Int -> Section
newSection id name lengthBars =
    { id = id
    , name = name
    , lengthBars = lengthBars
    , memo = ""
    , key = Data.Key.default
    , meter = Data.Meter.default
    }
