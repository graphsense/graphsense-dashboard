module Util.ExternalLinks exposing (addProtocolPrefx, getBlockExplorerLinks, getBlockExplorerTransactionLinks)

import Dict exposing (Dict)
import Model.Tx exposing (AccountTxType(..), getTxHash, parseTxIdentifier)


blockExplorerLinks : Dict String (List ( String, String ))
blockExplorerLinks =
    Dict.fromList
        [ ( "trx"
          , [ ( "https://tronscan.org/#/address/", "Tronscan" )
            ]
          )
        , ( "eth"
          , [ ( "https://etherscan.io/address/", "Etherscan" )
            , ( "https://www.oklink.com/eth/address/", "Oklink" )
            , ( "https://www.blockchain.com/eth/address/", "Blockchain.com" )
            , ( "https://blockchair.com/ethereum/address/", "Blockchair" )
            , ( "https://library.dedaub.com/contracts/Ethereum/", "Dedaub" )

            -- , ( "https://oko.palkeo.com/", "Palkeo" )
            ]
          )
        , ( "bnb"
          , [ ( "https://bscscan.com/address/", "BscScan" )
            , ( "https://www.oklink.com/bsc/address/", "Oklink" )
            ]
          )
        , ( "arb"
          , [ ( "https://arbiscan.io/address/", "Arbiscan" )
            , ( "https://www.oklink.com/arbitrum-one/address/", "Oklink" )
            ]
          )
        , ( "base"
          , [ ( "https://basescan.org/address/", "BaseScan" )
            ]
          )
        , ( "opt"
          , [ ( "https://optimistic.etherscan.io/address/", "Etherscan" )
            ]
          )
        , ( "pol"
          , [ ( "https://polygonscan.com/address/", "PolygonScan" )
            ]
          )
        , ( "avax"
          , [ ( "https://snowtrace.io/address/", "Snowtrace" )
            ]
          )
        , ( "gnosis"
          , [ ( "https://gnosisscan.io/address/", "GnosisScan" )
            ]
          )
        , ( "robinhood"
          , [ ( "https://robinscan.io/address/", "Robinscan" )
            ]
          )
        , ( "btc"
          , [ ( "https://www.oklink.com/btc/address/", "Oklink" )
            , ( "https://www.blockchain.com/btc/address/", "Blockchain.com" )
            , ( "https://blockchair.com/bitcoin/address/", "Blockchair" )
            ]
          )
        , ( "zec"
          , [ ( "https://blockchair.com/zcash/address/", "Blockchair" )
            , ( "https://zecblock.com/address/", "ZecBlock" )
            ]
          )
        , ( "ltc"
          , [ ( "https://www.oklink.com/ltc/address/", "Oklink" )
            , ( "https://blockchair.com/litecoin/address/", "Blockchair" )
            ]
          )
        , ( "bch"
          , [ ( "https://www.oklink.com/bch/address/", "Oklink" )
            , ( "https://www.blockchain.com/bch/address/", "Blockchain.com" )
            , ( "https://blockchair.com/bitcoin-cash/address/", "Blockchair" )
            ]
          )
        ]


blockExplorerTransactionLinks : Dict String (List ( String, String ))
blockExplorerTransactionLinks =
    Dict.fromList
        [ ( "eth"
          , [ ( "https://etherscan.io/tx/0x", "Etherscan" )
            , ( "https://www.oklink.com/eth/tx/", "Oklink" )
            , ( "https://www.blockchain.com/eth/tx/", "Blockchain.com" )
            , ( "https://blockchair.com/ethereum/transaction/", "Blockchair" )
            ]
          )
        , ( "bnb"
          , [ ( "https://bscscan.com/tx/0x", "BscScan" )
            , ( "https://www.oklink.com/bsc/tx/", "Oklink" )
            ]
          )
        , ( "arb"
          , [ ( "https://arbiscan.io/tx/0x", "Arbiscan" )
            , ( "https://www.oklink.com/arbitrum-one/tx/", "Oklink" )
            ]
          )
        , ( "base"
          , [ ( "https://basescan.org/tx/0x", "BaseScan" )
            ]
          )
        , ( "opt"
          , [ ( "https://optimistic.etherscan.io/tx/0x", "Etherscan" )
            ]
          )
        , ( "pol"
          , [ ( "https://polygonscan.com/tx/0x", "PolygonScan" )
            ]
          )
        , ( "avax"
          , [ ( "https://snowtrace.io/tx/0x", "Snowtrace" )
            ]
          )
        , ( "gnosis"
          , [ ( "https://gnosisscan.io/tx/0x", "GnosisScan" )
            ]
          )
        , ( "robinhood"
          , [ ( "https://robinscan.io/tx/0x", "Robinscan" )
            ]
          )
        , ( "trx"
          , [ ( "https://tronscan.org/#/transaction/", "Tronscan" )
            ]
          )
        , ( "btc"
          , [ ( "https://www.oklink.com/btc/tx/", "Oklink" )
            , ( "https://www.blockchain.com/btc/tx/", "Blockchain.com" )
            , ( "https://blockchair.com/bitcoin/transaction/", "Blockchair" )
            , ( "https://am-i.exposed/#tx=", "Tx Privacy Analyzer" )
            ]
          )
        , ( "zec"
          , [ ( "https://blockchair.com/zcash/transaction/", "Blockchair" )
            , ( "https://zecblock.com/tx/", "ZecBlock" )
            ]
          )
        , ( "ltc"
          , [ ( "https://www.oklink.com/ltc/tx/", "Oklink" )
            , ( "https://blockchair.com/litecoin/transaction/", "Blockchair" )
            ]
          )
        , ( "bch"
          , [ ( "https://www.oklink.com/bch/tx/", "Oklink" )
            , ( "https://www.blockchain.com/bch/tx/", "Blockchain.com" )
            , ( "https://blockchair.com/bitcoin-cash/transaction/", "Blockchair" )
            ]
          )
        ]


getBlockExplorerTransactionLinksAnchors : String -> String -> AccountTxType -> String
getBlockExplorerTransactionLinksAnchors network url at =
    case ( network, at ) of
        ( "eth", Internal _ _ ) ->
            if String.contains "etherscan" url then
                "/advanced#internal"

            else
                ""

        ( "eth", Token _ tid ) ->
            if String.contains "etherscan" url then
                "/advanced#eventlog#" ++ (String.fromInt <| tid)

            else if String.contains "oklink" url then
                "/log"

            else if String.contains "tronscan" url then
                "/event-logs"

            else
                ""

        _ ->
            ""


getBlockExplorerLinks : String -> String -> List ( String, String )
getBlockExplorerLinks network address =
    blockExplorerLinks
        |> Dict.get network
        |> Maybe.withDefault []
        |> List.map (\( url_template, label ) -> ( url_template ++ address, label ))


getBlockExplorerTransactionLinks : String -> String -> List ( String, String )
getBlockExplorerTransactionLinks network txHash =
    let
        txIdM =
            parseTxIdentifier txHash
    in
    case txIdM of
        Just txId ->
            blockExplorerTransactionLinks
                |> Dict.get network
                |> Maybe.withDefault []
                |> List.map (\( url_template, label ) -> ( url_template ++ (txId |> getTxHash) ++ getBlockExplorerTransactionLinksAnchors network url_template txId, label ))

        _ ->
            []


addProtocolPrefx : String -> String
addProtocolPrefx uri =
    if String.startsWith "http" uri then
        uri

    else
        "https://" ++ uri
