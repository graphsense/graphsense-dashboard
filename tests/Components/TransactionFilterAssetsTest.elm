module Components.TransactionFilterAssetsTest exposing (suite)

{-| The asset chips of the side-panel transaction filter: all on is no
filter, unticked assets are left out of `token_currency`.
-}

import Components.TransactionFilter as TransactionFilter exposing (Msg(..))
import Expect
import Set
import Test exposing (Test, describe, test)


withChips : List String -> TransactionFilter.Model
withChips assets =
    TransactionFilter.initSettings
        |> TransactionFilter.init
        |> TransactionFilter.withAssetChips assets


toggle : List String -> TransactionFilter.Model -> TransactionFilter.Model
toggle assets model =
    List.foldl
        (\asset m -> TransactionFilter.update (UserToggledAsset asset) m |> Tuple.first)
        model
        assets


tokenCurrency : TransactionFilter.Model -> Maybe String
tokenCurrency =
    TransactionFilter.getSettings >> TransactionFilter.getTokenCurrency


suite : Test
suite =
    describe "transaction filter asset chips"
        [ test "all chips on is no filter" <|
            \_ ->
                withChips [ "ETH", "USDT", "WETH" ]
                    |> tokenCurrency
                    |> Expect.equal Nothing
        , test "unticking one sends the others, comma-separated" <|
            \_ ->
                withChips [ "ETH", "USDT", "WETH" ]
                    |> toggle [ "USDT" ]
                    |> tokenCurrency
                    |> Expect.equal (Just "ETH,WETH")
        , test "ticking it again is no filter again" <|
            \_ ->
                withChips [ "ETH", "USDT", "WETH" ]
                    |> toggle [ "USDT", "USDT" ]
                    |> tokenCurrency
                    |> Expect.equal Nothing
        , test "the last chip on cannot be unticked" <|
            \_ ->
                withChips [ "ETH", "USDT" ]
                    |> toggle [ "USDT", "ETH" ]
                    |> tokenCurrency
                    |> Expect.equal (Just "ETH")
        , test "a change of the chosen assets counts as a filter change" <|
            \_ ->
                let
                    before =
                        withChips [ "ETH", "USDT" ]
                in
                TransactionFilter.hasChanged before (toggle [ "USDT" ] before)
                    |> Expect.equal True
        , test "reset turns all chips on" <|
            \_ ->
                withChips [ "ETH", "USDT", "WETH" ]
                    |> toggle [ "USDT" ]
                    |> TransactionFilter.update ResetTxAssetFilter
                    |> Tuple.first
                    |> tokenCurrency
                    |> Expect.equal Nothing
        , test "a chosen asset keeps its chip when the options change" <|
            \_ ->
                withChips [ "ETH", "USDT", "WETH" ]
                    |> toggle [ "ETH", "WETH" ]
                    |> TransactionFilter.withAssetChips [ "ETH" ]
                    |> TransactionFilter.getSettings
                    |> TransactionFilter.getSelectedAssets
                    |> Expect.equal (Just (Set.singleton "USDT"))
        ]
