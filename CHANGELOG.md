# Changelog
All notable changes to this project will be documented in this file.

The format is based on [Keep a Changelog](https://keepachangelog.com/en/1.0.0/).

## [26.12.4] - 2026-12-21

### Added
- French: translations, date and number formats
- Zcash: ZecBlock as a second block explorer for addresses and transactions, next to Blockchair

### Changed
- Path links mark the two ends neutrally: `SA_` (source) and `DA_` (destination); links with the former `VA_` / `PA_` still open. The annotations on the graph say "Source address" / "Destination address"
- Plugin API: `Route.Pathfinder.SourceAddress` / `DestinationAddress` replace `VictimAddress` / `PerpetratorAddress`
- Legend: a direct transfer goes "from one address to another", no longer "from one wallet"
- Messages when the lite networks do not answer say "Lite networks", like the settings (before "Lite blockchains")

### Fixed
- Menu: the "Statistics" label is centred in every language
- Saved graphs (`.gs`, "Open in new tab", duplicate) hold only the annotations of their own nodes: no longer those of deleted nodes or of a graph opened before in the same tab
- Opening a graph while another one still loads no longer adds nodes of the first to the second
- The annotation of a transaction that the API serves under another id (`<hash>` as `<hash>_I<n>`) stays with it, also in files saved before
- Saving keeps transactions that are still loading or could not be loaded; a notice says how many the API left out

## [26.12.3] - 2026-12-15

### Changed
- Graph filter, activity strip: bars in a short case without folded pauses are at most 12 px wide, as everywhere else on the strip (26.12.2: 24 px)

## [26.12.2] - 2026-12-15

### Changed
- Graph filter, activity strip: a short case without folded pauses uses the whole width, so its first and last bar sit at the strip's ends, under their dates; bars are at most 24 px wide
- The selection halo around an address is a little smaller, still outside the cluster ring

## [26.12.1] - 2026-12-15

### Fixed
- Annotate (toolbar, multi-selection toolbar, context menu) puts the cursor in the label box, so a label can be typed right away
- Align horizontally no longer moves a selection whose rows already line up; nodes in the same column keep their order and each row is aligned on its own
- An account transaction whose sender or receiver is not on the graph (e.g. after "Open in new tab" on a selection that leaves one out) still shows its edge to the address that is
- A graph opened in a new tab ("Open in new tab", Ctrl/Cmd+D), from a .gs file or an import link is centered on screen once loaded, instead of showing wherever its nodes were saved

## [26.12.0] - 2026-12-15

### Added
- Filters on the Pathfinder graph, from the filter icon in the toolbar:
  - Hide tiny transfers: under 10 in the chosen fiat currency by default; the limit can be changed (steps of 10) and is kept as a preference. On UTXO networks a transaction counts with its largest output shown on the graph, or, with none shown, with the sum of its inputs shown
  - Assets: one chip per asset on the graph; both legs of a swap stay when either asset is shown
  - Time: any time, one day or a date range, typed or picked on an activity strip that shows the transfers per day (in UTC or local time, as the dates are shown). A click on a bar picks its day, a drag picks a period, and the start and end lines of a picked period can be dragged on their own. A drag keeps following the pointer when it leaves the strip and can start beside the bars. Long stretches without transfers are folded so busy days keep their width
  - Filtered transfers are hidden together with the addresses only they reach; starting points stay on the graph, greyed out, and a selected node the filters hide leaves the selection. "Grey out instead of hiding" shows the hidden part dimmed instead
  - A row below the toolbar names each active filter (with an × to remove it) and how many edges are hidden; the filter icon shows how many filters are on. Transactions that arrive hidden, e.g. from an expand, get a short notice
  - Filters are not saved in `.gs` files and are not part of undo
- Focus mode: F, "Focus on address" (or transaction, or selection) in the context menu or the Focus button next to the filter button greys out everything that is not up- or downstream of the selection (one node), not on a path between them (two nodes), or not up- or downstream of any of them (more nodes). The status row names how many source and destination addresses are in focus; its "keep time order" switch keeps only transfers that could have carried the money in time order (transaction mode). F or the button again, Esc or the chip's × leave focus
- Overview map, bottom right: appears when part of the graph is off screen, shows the whole graph as the filters leave it with the visible part framed; click or drag on it to move there. The – hides it, "Show overview" brings it back
- Multi-selection: the side panel shows what is selected (addresses, transactions, clusters), the value that moved on the graph into, out of and within the selection, and the selected addresses' totals, balance and active period, with lists of the selected items. A small toolbar above the selection offers clear, align, annotate, open in new tab and remove from graph
- Shift+click adds to and removes from the selection, like Ctrl/Cmd+click
- While typing in the Pathfinder's main search bar, addresses and transactions already on the graph that match are highlighted and the rest greyed out; a query that matches nothing on the graph greys out nothing
- Bridges: when the API names the transfers that carry the funds between the user and a bridge leg (`from_route` / `to_route`), Pathfinder draws them as transfer edges from the user's address to the bridge, left to right
- Transaction filters in the side panel (address transactions, links between addresses, transaction flows) pick assets with the same chips as the graph filter and can show several assets at once

### Changed
- A selected address or transaction gets a light blue halo with a thin blue rim instead of the brown ring, and the marker above a selected node is gone. With a cluster ring around the address as well, a small gap keeps the two apart
- Focus and the graph filters share one status row with one "Clear all"
- Toolbar order: Undo before Redo, Annotate before Delete
- The on-graph search (Ctrl/Cmd+F) no longer greys out the whole graph when nothing matches; its box already says so
- Expanding an address onto a CoinJoin (mixing) transaction stops at the CoinJoin: it no longer places the CoinJoin's biggest input or output as if the funds came from or went there, and an info box explains why. An address can still be picked from the transaction's inputs/outputs table
- The expand handles are disabled on every address whose own tags mark it as a service that pools funds (exchange, DEX, bridge, mixer, market, gambling, payment processor, wallet service, ATM, lending, custody), not only on exchanges. A service concept counts when it is the address's top concept or carries at least 30% of the tag weight, so a single weak mention does not disable tracing
- Expanding a service address explains in plain words why it cannot be expanded and how to follow single transactions from the side panel ("Cannot expand a service")

### Fixed
- Escape closes an open filter or settings popover first, before it leaves focus or clears the selection
- Closing the details panel of a selection, or clearing a multi-selection, now also takes the selection marks off the nodes; they stayed drawn as selected and the selection was stuck
- Select all (Ctrl/Cmd+A) leaves out the nodes the filters hide
- The search placeholder in English read "Address, transaction, Actor"; actor is lower case now, like the other kinds
- The harmless browser warning "ResizeObserver loop completed with undelivered notifications" no longer shows up as an "An unexpected error occurred" toast (seen e.g. right after the first login)
- After an address was dragged, the first transaction (or address) added next to it sometimes landed one row higher instead of straight beside it

## [26.11.0] - 2026-11-25

### Added
- Actor dialog with an actor's details: logo, legal name, websites, categories, jurisdictions, number of tags, social media and GitHub links. Opens from the actor's name in the side panel, an actor chip in the address tables, "Learn more" in the actor tooltip, and an actor search result
- Actors can be found with the main search boxes (top bar and Pathfinder), at most five below the addresses and transactions
- Tags list for an actor ("Show tags" in the actor dialog): its tags across all its addresses, loaded while scrolling up to the first 1000 (a note says so when there are more). A click on an address adds it to the graph; every address can be copied
- The bridge panel names the bridge protocol and links its explorer (Across, Relay, Wormhole, CCTP), where the REST API sends them
- Bridges whose tokens are not in the token registry are drawn as a Bridge TX edge; the unregistered side shows "Unsupported token" instead of an amount. Needs a REST API that reports such bridges
- Hovering an address makes the cross-chain icon glow on the same address on other chains in the graph
- "Report a tag" can state the wallet type of the address: hot, cold, deposit or other

### Changed
- Bridges are laid out left to right in the order the money moves, from the sender through the bridge to the recipient; the receiving side used to be mirrored and pointed back to the left. Addresses already on the graph for another transaction stay where they are
- The dashboard follows the system's light or dark mode: the setting is now System (default), Light or Dark. PNG and PDF exports stay light
- Downloaded graph files are named after the graph (`<timestamp> <graph name>.gs`); a graph opened by a plugin takes the name the plugin gives it
- Tag tooltips list labels ranked and one per line instead of as one comma list: actor labels first, then by confidence; blank and duplicate labels are dropped. The side panel's label chips use the same order
- An actor label inherited from the cluster ranks below the address's own labels
- The actor tooltip shows three jurisdictions and "... and N more"
- While Ctrl/Cmd is held, the toolbar shows the selection tool as active
- A half bridge's note names the source chain, where the REST API sends it
- Timeouts (408) and unavailable services (503) from the API get readable messages instead of "bad status"

### Fixed
- Swaps no longer put nodes on top of each other in a transaction with several swaps
- A bridge's second leg no longer shows up somewhere else first and then jumps into place
- With grid snapping on, a dragged bridge or swap icon snaps to the grid
- Scrolling to the end of a long list and stopping there no longer keeps loading page after page
- Native bridge legs are drawn, shown at the bridged amount and with their fiat value
- An exchange's own deposit wallet tag no longer counts as a tag of another kind: such addresses keep the exchange icon in the in/output list and on the graph
- The address panel shows the tag icon in front of the categories also for an address tagged only as an exchange
- The address panel leaves out the First/Last usage rows when the address has no transaction for them
- Addresses still load once the API stops sending the deprecated address `status` field (planned after 2026-12-31)
- Multi-select no longer stays on when the browser missed the release of Ctrl/Cmd
- Tooltip rows keep a gap between label and value

### Security
- npm dependencies updated (vite 8.3.8, dompurify 3.5.0, source-map-js 1.2.4, brace-expansion, minimatch)
- The dev server and the preview listen on 127.0.0.1 only (`DEV_HOST` opens them on purpose); they were reachable from the whole network
- `tools/proxy-iknaio-api.sh` answers CORS only for local origins; it used to allow every origin with credentials

## [26.10.1] - 2026-10-30

### Fixed
- The request quota on the settings page no longer reads "unlimited" when the gateway sends the rate-limit reset as a fraction of seconds (`43.53`); fractions round up, so the reset countdown never shows less time than is left
- Rate-limit headers that are present but cannot be read (a value that is not a number, or an incomplete set) no longer make the quota read "unlimited": the last known quota stays, and before there is one it reads "unknown"
- A link or recent search for a network the account no longer has (e.g. a lite network after losing access, or with lite networks switched off in the settings) says that the network is not available, instead of "Unknown URL"

## [26.10.0] - 2026-10-29

### Added
- Plugins can react to the user info from the user endpoint with the new `updateByUserInfo` update hook (username, expiration, and whether the account has an email address, from the portal's `has_email`)
- `View.Page.view`, a shared frame for pages with a title (title, optional subtitle, an optional action such as a help button at the right of the title row), left-aligned with its content at most 1440px wide (the frame itself spans the window, so its scrollbar is at the window edge), so plugin pages stop styling the generated page component each in their own way

### Changed
- Plugins look up the clusters of addresses with `BulkGetAddressClusterEffect` (bulk operation `get_address_cluster`), which replaces `BulkGetAddressEntityEffect`. The unused `BulkGetEntityEffect` and `BulkGetEntityNeighborsEffect` are gone, together with the entity-named bulk operations nothing called
- Cluster neighbor lists read a neighbor's cluster from `cluster` instead of the deprecated `entity` field, so they keep loading once the API stops sending it
- On a lite network the address side panel shows a plugin's buttons only if the plugin says they work there, like the right-click menu greys out its entries. Plugins opt in with `addressSidePanelHeaderOnLiteNetworks`; so far this hides the neighbor search ("Find services"), which needs address relations lite networks do not have
- In the address side panel, rows that plugins add to the tags section come after core's own (actor, tags, networks), whatever order the design has them in
- The "Lite networks" switch on the settings page no longer has an explanatory text under it

### Fixed
- A bech32 address written in all uppercase (`BC1Q…`, `LTC1Q…`, as QR codes show it) is the same node on the Pathfinder as its lowercase form. Opening it by link and then adding it from the search no longer puts the address on the graph twice
- The search shows an address found for an uppercase bech32 query (needs the matching Web API fix), with the typed part marked like for a lowercase query. A base58 address that starts the same way by chance (LTC `L` + `TC1…`) still shows too
- A saved graph with an uppercase bech32 address (possible since the API accepts that spelling) opens with the lowercase id the API serves, so the node gets its data and is not added a second time; a graph saved with both spellings opens with one node
- A mixed-case bech32 address (`Bc1q…`) that is not found is named as such in the not-found dialog and the search message ("upper and lower case are mixed"), instead of only "there are typos"; base58 addresses that start like bech32 by chance (LTC `L` + `TC1…`) are not affected

## [26.09.1] - 2026-10-15

### Added
- Dialogs can be moved by dragging their top strip, e.g. to read the graph behind them; the cursor turns into a hand there. Releasing a drag outside the dialog no longer closes it, and the next dialog opens in its usual place
- Escape closes the open statusbar message list; on the Pathfinder it closes only the message list, the selection and on-graph search are left alone

### Changed
- The backdrop behind dialogs is lighter, especially in dark mode
- The collapsed statusbar is a small patch in the bottom-right corner (version and an up-chevron, highlighted on hover) instead of a full-width bar; while something is loading it spans the page right of the sidebar, with the message on the left. The open message list scrolls, has a top border, and its scrollbar no longer runs under the close button

### Fixed
- When the lite networks' data service does not answer, the app keeps working on the core networks: a notice says that the lite blockchains are unavailable (once per outage), the search says that its results cover the core blockchains only, a failed request on a lite network is not retried, and the "Lite networks" switch stays visible in the settings. Before, a reload during such an outage left the app without any network. Needs a graphsense-lib with the external backend outage handling

## [26.09.0] - 2026-09-30

### Added
- New EVM networks: BNB Smart Chain, Arbitrum, Base, Optimism, Polygon, Avalanche, Gnosis and Robinhood Chain, with currency icons and explorer links
- Lite networks: networks with a reduced feature set are marked with a "Lite" badge, and features they do not support are hidden or greyed out
- A "Lite networks" switch on the settings page (where lite networks exist); when off, their nodes on the graph are shown faded
- The app asks the backend which features each network supports and hides the ones that are missing
- Counts the backend reports as lower bounds are shown with a trailing "+" (e.g. `500+`)
- Black and white tag icons for blacklisted and whitelisted addresses
- Hovering a transaction also highlights its internal and token transfers
- Swaps and bridges show per-leg assets and fiat values; a swap icon can be dragged to move its edge
- Clicking an unknown currency copies its contract address
- On lite networks, the next transaction in each direction is prefetched, so expanding is instant
- Labels are hidden step by step when zooming out and return when zooming in
- "Open in new tab" for a multi-selection, and Ctrl/Cmd+D to duplicate the whole graph into a new tab
- Keyboard shortcuts: Ctrl/Cmd+K focuses the address search; holding Ctrl/Cmd shows a shortcut overlay; toolbar tooltips and a "Keyboard shortcuts" help entry list them

### Changed
- The ledger statistics no longer show label and tagged-address counts
- The cross-chain row in the address details shows two networks and a "+N" counter for the rest
- Supported-token pills are capped at ten, with a "+N" pill for the rest
- Cluster addresses are added below the selected address
- Statistics and capability requests time out instead of waiting indefinitely

### Fixed
- The search dropdown scrolls instead of growing past the bottom of the screen
- A search without results now names the networks that were searched, and Enter shows a not-found message
- Pasting several identifiers reports which ones could not be added and why
- Opening a saved graph no longer moves nodes when swaps or bridges load, and no longer fails on networks the account cannot access
- Addresses without transactions of their own can be opened
- Deep links with checksummed addresses or to token/internal transfers work again
- The balance token list no longer clips after about five rows
- "Align horizontally" keeps all selected nodes on the row
- Plugin context-menu entries are greyed out on multi-selections
- The statistics page scrolls instead of clipping content

## [26.08.1] - 2026-08-28

### Fixed
- Version number was left on rc.2

## [26.08.0] - 2026-08-28

### Added

- A `.gs` file can be opened by dragging it onto the load box on the landing page. The box grows while a file hovers over it, and the drop runs through the same validation and import path as the toolbar's open button, so a legacy pf1 file still gets the retired notice rather than a decode error. Dropping a file anywhere else on the page no longer makes the browser navigate away from the app
- Middle-clicking the logo opens the start page in a new tab; a plain click still navigates in place
- Plugins can set the browser page title per route, through a new `pageTitle` hook on the view interface
- Regression coverage for the parts of the app that are reachable without a browser — routes, `.gs` serialization, i18n, the generated API client, and Pathfinder scenarios driven through the real update and view. Fixtures come from the response examples in the OpenAPI spec, so the suite needs no API key and no network
- The settings page shows the username above the expiration date, taken from the `username` field of the user endpoint's response. The row is left out when that field is absent or blank, so nothing changes against a backend that does not send it
- A browser test layer (`make e2e`, Playwright) covering what `Update`/`View` cannot reach: that the shipped bundle boots without console errors or uncaught exceptions, that the elm-safe-virtual-dom patches are actually present in the build, and that the ports work end to end — saving a `.gs` file and reading it back, the Ctrl/Cmd+S chord the browser competes for, and settings surviving a reload via localStorage. All backend requests are answered by fixtures matched on path, so the suite needs no API key and cannot reach a real instance
- The production build now fails when it would ship without the elm-safe-virtual-dom patches, which previously produced runtime DOM crashes that no check caught: the existing guard inspects the patched package clones, not the compiled output

### Changed

- Plugins are discovered from whatever is checked out in `plugins/` instead of being registered by hand in `config/Config.elm`, which no longer mentions them at all. Core calls each plugin's hooks directly rather than through a record of functions threaded through the update loop
- `tools/check_lang.mjs` takes `--lang-dir`, `--src` and `--baseline`, so a plugin can point it at its own `lang/` and `src/` from its own repository. Nothing checked plugin translations before: core's run only ever sees core's files, so a key added to a plugin's `en.yaml` and forgotten in its other locales showed English to those users in silence
- `tools/check_lang.mjs` finds a `View.Locale` key that elm-format put on the line after the call. Every interpolated string in the codebase is written that way, and read a line at a time they were not reported as computed but missed outright — the one failure mode this check must not have. Six more keys in core are now covered
- Production builds minify with rolldown's oxc minifier (vite 8's default) instead of terser, cutting minification from 16.5s to 4.1s per bundle. Shipped size is unchanged in practice: 5.7% smaller uncompressed, within 1.6% gzipped
- Dead-code detection (unused exports, type constructors and constructor arguments) now runs in CI, and about 3,400 lines of already-unreachable code are gone: pf1 leftovers, 16 modules nothing imported, and four features whose messages nothing could send. Detection was previously impossible to run reliably because plugins live in separate repositories and are not always checked out, so a core function only a plugin used looked dead; `src/PluginApi.elm` now records that surface
- The landing page, the search field, the statistics page and the status bar are rendered from the generated Figma components instead of the hand-written theme layer, which is what made removing that layer possible. They match the rest of the app and do the same things as before
- Dependencies with published advisories are bumped, and `elm-hovercard` moves to 5.1.0

### Removed

- Pathfinder 1.0, the legacy graph tool. Any `/graph/*` URL now lands on a dedicated "Pathfinder 1.0 retired" page linking to the current Pathfinder, and opening a legacy pf1 `.gs` file shows that notice instead of a generic decode error
- Removed legacy theme based styling (from directory ./themes and configured in config/Config.elm)
- Removed config/Config.elm. Plugins are installed from the ./plugins directory directly. Configuration of plugins is achieved via environment variables.

### Fixed

- Every plugin's tooltip is rendered, not just the first one's. The generated `tooltip` hook stopped at the first plugin that returned something, and a plugin cannot report "no tooltip open" — `Components.Tooltip.Model` is opaque and its view is an empty node while closed — so a second plugin's tooltips silently never appeared
- A URL that could never parse — a typo, or a link into a plugin namespace that has since been renamed — put the app into a 50ms busy loop that no user action escaped. Such URLs are still retried while the statistics response is outstanding, since a deep link cannot resolve its network segment before then, but once that has settled the app stays on the current page and reports the unknown URL
- Exporting the address transaction table as CSV with the utxo-only filter set hung: those rows come from the `WorkflowNextUtxoTx` chain walk, whose responses go to the table rather than to the export, so the download never started and the spinner kept turning. The export now writes out the rows the table holds, since no server-side query reproduces that filter
- Exporting a transaction table that no rows matched hung for the same reason from the other end: with no addresses to look up there was no tag request to answer, and nothing completed the export
- The "show fiat and crypto" display setting was saved but never restored, so it reverted to off on every reload
- The open-graph dialog did nothing: the removed `exportGraphics` port was still wired up in `main.js` and threw during startup, which silently killed every subscription registered after it — file open, plugin ports and settings persistence included
- Search missed hits when the query was pasted from a PDF: letter pairs such as `ff` arrive as single ligature glyphs, which are now folded where the query enters the model, so the request, prefix filter, highlighting and Enter-navigation all agree
- Long notification messages without an explicit title (e.g. the Case Connect no-writable-group warning) did not wrap and overflowed the toast — they now wrap within the notification
- Opening a tag label or actor whose name contains `/`, `?` or `#` did not work: the name went into the URL unescaped, so a slash silently dropped the route and a question mark truncated the name. Labels and actor ids are now percent-encoded in the URL and decoded when it is read; links written before this still open
- The German heading for the addresses of a cluster read `Adressen des Clusterss` — one `s` too many

## [26.07.3] - 2026-07-17

### Changed

- upgrade elm-test-rs
- remove "Dev" suffix for new figma components
- add "width:100%" for text nodes

## [26.07.2] - 2026-07-14

### Added

- Support for the new backend fresh clustering: addresses now use the fresh cluster id (falling back to the legacy one), so cluster highlighting, sibling hover and cluster lookups work on instances with fresh clustering enabled

### Changed

- Improved Romanian translation based on feedback from Romanian speakers
- Upgrade to Elm Compiler 0.19.2 (re-applied after the revert in 26.07.1), now guarded so that a build without the patched `elm-safe-virtual-dom` packages fails loudly instead of shipping runtime DOM crashes

### Fixed

- Pathfinder keyboard shortcuts (Ctrl/Cmd + F, S, E, Z, Y, A) sometimes did nothing: they only triggered if the modifier key was still held when the letter was *released*, so lifting Ctrl/Cmd slightly first swallowed the shortcut, and on macOS they rarely fired at all. They now trigger on key press.
- Infinitely scrolling tables now react to container resizes (e.g. resizing the browser window or side panel), so the visible rows and the loading of further rows stay in sync with the actual table height
- Stale assets in the build pipeline: generated theme, plugin and public files are now regenerated when their sources change, so builds no longer ship outdated artifacts

## [26.07.1] - 2026-07-13

### Changed

- Reverted the Elm 0.19.2 compiler upgrade of 26.07.0, which caused runtime errors

## [26.07.0] - 2026-07-08

### Added

- Romanian translations
- Deep link to open a graph by API download id: `?import=<id>` downloads the `.gs` file from the REST `/download/<id>` endpoint and opens it on load
- Actor is now shown in the address tables (neighbor and related addresses) when available
- Export dialog option to export only the visible inputs/outputs of a transaction to CSV (enabled by default), with a help tooltip explaining the trade-off

### Changed

- CSV export of very large transactions is now capped to keep file sizes manageable: only flows touching an address visible on the graph are included, a note column marks affected rows, and a notification lists the trimmed transactions
- Auto-linking in transaction tracing mode now skips smart contract addresses, keeping contract-call noise out of traces
- Tron transaction hashes are displayed without the `0x` prefix in the transaction details
- Tags table label and source columns now truncate to the exact pixel width of the column (using per-character widths, scaled for font size and letter spacing) instead of a fixed character count, so labels full of wide glyphs no longer overflow
- Upgrade to Elm Compiler 0.19.2
- Removed addressContextMenu plugin hook for Graph

### Fixed

- Sorting of infinitely scrolling tables: fixed a sorting bug and made sorting stable, so rows with equal values no longer jump around
- Opening `.gs` files containing addresses with mixed casing: addresses are now normalized on load, so nodes and edges match up again
- Startup crash on hard reloads ("TypeError: stepper is not a function") when a browser extension or embedded iframe dispatched an event into the app during the initial render
- Actor hover in the address details panel
- Tags table: the source link now shows the full value in a tooltip when it is shortened
- Address details no longer shows a tag icon or tag section for addresses that have no tags (previously this could leak in via the pubkey/cross-chain related-addresses section), keeping the details panel consistent with the graph node and the tags list

## [26.06.1] - 2026-06-02

### Added

- Keyboard shortcut (Ctrl/Cmd+O) to open a `.gs` file, with the file picker pre-filtered to `.gs` files

### Fixed

- Restored vertical panning when navigating with the keyboard, so the selection no longer jumps out of view on tall graphs


## [26.06.0] - 2026-06-01

### Added

- On-graph (local graph) search: find nodes and edges on the current graph, with 0x-agnostic hash matching, up/down keyboard navigation of results, dimming of swap and bridge conversion edges, and the current match preserved across recomputation
- Keyboard shortcuts for undo, redo, save, and export/print on the graph
- Lazy rendering of edges for better performance on large graphs

### Changed

- Recent searches are now grouped like normal searches
- Right-click now selects the address and disables select mode; improved right-click behavior
- Pan to a transaction that is already on the graph; removed pan-to-node on click
- Truncate long tag labels to avoid overlap
- Completed the entities → clusters rename

### Fixed

- Gray indirect tag icon turning white in dark mode
- Missing aggregated edges after saving and reloading a `.gs` file
- Stuck modifier key
- Context menu casing
- Panning during auto-expand

## [26.05.1] - 2026-05-11

### Fixed

- Select address on right click (show correct context menu options)

## [26.05.0] - 2026-05-07

### Added

- Expand a transaction directly from the inputs/outputs table (with expand icon and keyboard shortcut)
- Auto-expand of UTXO-linked transactions, add continue-finding info box, to continue skip chains 
- 10 last recent changes are now saved and displayed
- Automatic retry for failed requests, with retry status shown in the status bar
- New transaction filter component with tx-based quickfilters.
- New tooltip/hovercard component, plus a plugin tooltip interface
- Legend item for auto-tracing
- Auto-focus of Search field on entering empty pathfinder
- Ctrl+A shortcut to select all nodes on graph

### Changed

- Inputs/outputs table is now infinitely scrollable
- Renamed "Sending/receiving addresses" to "Inputs/Outputs"
- Retired `/entities/` endpoints in favor of `/clusters/` -> backend deprecations
- Cross-ledger list shows a "more info" button that opens the public key table; collapsed cross-chain entries show three dots with a tooltip
- Keep multi-selection when ctrl+clicking the graph background; ctrl+click on an already-selected tx/address toggles it
- Remove selection when starting multi-selection without ctrl pressed; keep selection if pressed.
- Tooltips stay open on hover and close on click; improved opening/closing delays
- Refined tag icon positioning and new info icon
- UI codegen rewrite, supporting generation frame by frame.

### Fixed

- Clicking a cross-chain address moves the graph to the added address
- Display the actual length of inputs/outputs in transaction details
- Stuck loading spinner on PDF export when the dialog is closed
- Path coloring on reverse edges
- Don't show change badge if the transaction is a coinjoin
- Tooltip bug with multiple change outputs
- Auto-expand getting stuck on self-loops
- Transaction filter popup positioning
- Tag summary handling without cluster
- Handling of non-existent or broken actor images
- Standalone Docker deployment
- UI codegen sanitization for names starting with a single lowercase letter
- Several translation fixes

## [26.04.0] - 2026-04-02

### Added

- Indirect tags support (tags inherited through cluster membership)
- Cross-chain address indicator on address nodes
- Mixing transaction detection and visualization (icon, variant styling)
- Use new change heuristics from backend
- Privacy analysis link for BTC transactions
- Unsupported swap notice
- Persistent transaction filter configuration 
- Infinite scrolling tags table

### Changed

- Default to showing biggest non-change output when loading transactions
- Right mouse button selects nodes
- Cluster tags shown in tags list
- Migrated codegen from shell to JavaScript (ts-node)
- Address node icons use more generic approach
- Improve code generation from figma

### Fixed

- Fix Safari label placement (dominant-baseline on tspan)
- Fix transaction node with mixing variant
- Fix file import handling

## [26.03.2] - 2026-03-17

### Fixed

- Fix category display in related addresses and neighbors table
- Refresh address details on opening
- Align search behaviour on landing page and pathfinder
- Fix Safari label placement

## [26.03.1] - 2026-03-13

### Fixed

- Broken file import

## [26.03.0] - 2026-03-12

### Changed

- Unified export options dialog instead of separate toolbar options
- Highlight cluster sibling addresses on hover
- Supported token currencies loaded on startup
- Rename "unknown" category

### Fixed

- Remove cluster color after removal of siblings
- Improve lazy rendering
- Fix docker build with symlinked plugins

## [26.01.7] - 2026-03-11

### Fixed

- Fix duplicate entries in cluster addresses table
- Limit display of tags in sidepanel
- Improve display options wordings
- Leave focus of search input field after result selection

## [26.01.6] - 2026-02-26

### Fixed

- Get rid of foreignObject in annotation labels to fix image generation from SVG in Chrome

## [26.01.5] - 2026-02-24

### Fixed

- Use lydell/elm-safe-virtual-dom to fix runtime issues with browser extensions.
- Improve wording on tooltip.

## [26.01.4] - 2026-02-19

### Fixed

- Show cluster addresses sorted by tag confidence as served by the REST API

## [26.01.3] - 2026-02-12

### Fixed

- Infinite loop in collision avoidance.

## [26.01.2] - 2026-02-03

### Fixed

- Avoid moving graph on adding new nodes.

### Added

- Option to disable collision avoidance for nodes

## [26.01.1] - 2026-01-30

### Fixed

- Handle errors in tag summary bulk retrieval 

## [26.01.0] - 2026-01-30

### Added
- Display option to show both fiat and crypto value on graph
- Auto filter transaction table by the asset of the recent tx of the selected address
- Add error message for not found transactions
- Add error message for 401 (not authorized) errors
- Add loading spinner when exporting graph as image/pdf
- Add notification on export success/error
- Add timestamp to pdf/png export filename
- Export graph as PDF
- Download graph transactions as CSV with fees
- Allow annotation of multiple nodes at once
- Spanish translation
- Show PF1 deprecation notice on loading old gs files

### Changed

- Handling of environment variables
- Improved error handling at plugin dependency installation
- Move generate.js to tools/
- Renamed "TRANSLATION_FILES_HASH" to "CACHE_BUST"
- Aligned translation files, simplified lookup keys, added couple of missing translations 
- Changed logout behaviour to browser redirect
- Auto-tracing of txs depends on the latest tx added to an address instead of the timestamp
- Load the Sub-Transaction if a requested Account Tx contains only one Sub-Tx
- Handle 400 errors like 404 errors
- Offload pdf/image export to web worker for better performance
- Optimize pdf export size
- Better node adding spacing
- Better readability for UTXO edge labels
- Don't allow overlapping nodes on user move
- Better collision detection on adding nodes
- center nodes horizontal button
- More colors in annotation dialog
- Improved context menu handling
- Search adds new txs and addresses to viewport center
- Improved error message for unhandled JS exceptions
- Draw edge label on top of edges to improve readability

### Fixed

- Fix multiple CSV downloads when exporting graph transactions with addresses from multiple networks
- Filter commented plugins
- Fix date format
- Fix 401 error message
 
## [25.11.5] - 2025-12-16

### Fixed

- Fix data loading issue in side panel sub transaction table
 
## [25.11.4] - 2025-12-09

### Fixed

- Fix data loading issue in side panel tables and improve caching

## [25.11.3] - 2025-12-04

### Fixed

- reset url if address is removed

## [25.11.2] - 2025-11-21

### Fixed

- improve csv download message, add italian
- fetch tag summeries for csv export
- merge utxo inputs/outputs into csv output
- extended warning for add tag
- allow canceling request on table loading avoiding loading data into table from older requests
- include best cluster tag in neighbor table tag summary request


## [25.11.1] - 2025-11-10

### Fixed

- Multiselect tool only works with an existing address selection
- Closing of transaction table in address side panel

## [25.11.0] - 2025-11-07

### Added

- add new tag type attribute hover description
- add csv download to relation txs and address txs tables
- show tx hash option
- UI - Add note to Cluster info that info is based on multiple-input heuristics
- add help to tracing mode switch
- Tagging - Some users mistake reporting a tag by connecting to case: added additional warning
- UI - Add Retirement warning to PF1

### Changed

- use dash in date range filter
- rename relations->relationships, Relation->Beziehung
- sync url with transaction table
- faster actor search
- improve possible service handling
- UI - make toolbar components stack on small screens
- UI - Improve search feedback
- UI - Shorten Tx hash in Search
- UI - Rename tx/agg toggle to Transaction level/Relation level
- improve tx placement, disable autolink for nbrsearch and multiadd
- Use includeSubTxIdentifiers field in search endpoint

### Fixed

- fix table filters
- only show loading spinner if table is really loading
- fix: assets filter incomplete
- set scrollTop 0 on InfiniteTable.reset
- show daterangepicker button if not dates set
- fix: reset all filter in tx table
- fix missing tooltip in relations table
- fix: open in new tab only active on single selection
- fix search bar highlighting
- fix deletion of conversion edges


## [25.09.3] - 2025-10-03

### Fixed
- path endpoint was casing sensitive
- better handling for eth addresses with and without 0x prefix
- tag loading issue (new tagsummary data did not overwrite old tags.)

## [25.09.2] - 2025-09-23

### Fixed
- loading token transactions from relation table
- show same value in neighbors table as on relation edge label 
- loading infinite table with only one item which is filtered
- showing tooltips from plugins

### Changed
- show cluster size number in data tab
- improve preselecting the related addresses table type


## [25.09.1] - 2025-09-08

### Fixed
- show whole graph on loading from .gs file
- show infinite table after closing/opening the table tab in the side panel

## [25.09.0] - 2025-09-05

### Added
- edge shadow on transactions
- sorting to timestamp columns
- swap and bridge transaction support (rendered as special edges)
- new address clustering (by public key), now displayed in the clustered addresses dropdown table.

### Changed
- auto remove dangling addresses on unchecking all txs
- made tables "infinitely" scrollable
- Overhauled Tx Details Panel in Account model currencies (now show base tx and a list of sub txs, instead of the sub tx directly)

### Fixed
- fix missing translation
- infinite table with sorting
- rendering of self loops in account model currencies
- fixed ambiguous handling of sub tx hashes (could lead to users being able to add the same payment twice to the graph)

## [25.08.1] - 2025-08-07

### Added

- add hint to report tag icon

### Changed

- Minor label changes
- reporting tags form: hide actor field description if filled

### Fixed

- remove sort handle on neighbor value column
- fix hovering agg edges


## [25.08.0] - 2025-08-01

### Added
- Aggregated tracing mode allowing to get a overview of the interactions between addresses (complementing the existing tracking mode)
- Automatically find transactions between added addresses in transaction tracing mode


### Fixed
- Mac shortcut handling (Meta keyup related problems) never leaving ModKey mode
- Backspace node removal handling in textareas (accidental removal of nodes)
- Disable side panel tabs if there is no data
- color whole path in transaction annotation color
- make values in account address txs absolute, fix #505
- decrease zoom step by zoomfactor, fix #503
- make datepicker focus the latest date, on relation txs the latest tx
- fix fiat currency switch
- fix path fill with none instead of transparent

## [25.07.0] - 2025-06-23

### Added
- tag reporting fearture, users can now submit new tags if something is not annotated correctly.


## [25.06.1] - 2025-06-13

### Added
- route to prefilter tx table (e.g. pathfinder/{network}/address/{address}/transactions?from=2016-03-10T14:00:00Z&to=2016-03-10T16:00:00Z) (closes #499)

## [25.06.0] - 2025-06-06

### Added
- Legend/help to pathfinder 2
- advanced filtering of transaction table (in, out, asset type in account model currencies)
- Add multiple txs (page) to graph for input/output table and tx table

## [25.05.5] - 2025-06-03

### Fixed

- 6b691bd1 refactor addressesAdded/entitiesAdded hooks

## [25.05.4] - 2025-05-30

### Fixed

- 64460e2b only check addresses of same network for relations

## [25.05.3] - 2025-05-28

### Changed

- 4c9f7b06 auto remove dangling addresses on unchecking txs in table
- 174896dc auto place neighbors in graph, fix #464, fix #478

### Fixed

- bc6e4a09 correct auto-expand for following assets of token transactions, fix #475

## [25.05.2] - 2025-05-15

### Fixed

- 505fdbab check shallPushHistory for AddressDetailsMsgs
- d4f3f8b7 fix selection box
- 5b3d1b54 scrollable token list
- 801e2c60 fix actor label display on address 

## [25.05.1] - 2025-05-07

### Fixed

- Annotation label style
- Minor layout issues in side panel

## [25.05.0] - 2025-05-02

### Fixed

- d2999371 go to root Pathfinder url on restart
- c84bfe61 make button behave like button
- 53e0f10a add a cache bust hash to translation yaml url
- b105ba87 fix actor display
- be41e47d fix tx hash/identifier ambiguity (closes #476)

### Changed

- 6522743d show tagged addresses and cluster addresses in one table
- 90fe99f4 extend sidepanel maxheight
- e5dda9e5 increse notification delay
- 23ada568 reordered Pathfinder settings
- f3896dc4 new token display in eth address details (closes #470)
- 1643364f allow multiple paths in show path plugin interface, select address nodes on new path

### Added

- b77aedd3 plugins elements in side panel header placed in row

## [25.04.2] - 2025-04-28

### Added

- Cache busting hash to translation request urls.

## [25.04.1] - 2025-04-08

### Added

- Checkbox component

### Changed

- Shorten tooltip display
- Plugin build solely depends on configured plugins in config/Config.elm now
- Improved codegen memory consumption

### Fixed

- Fixed Makefile targets plugin-theme-refresh, check-plugin-exists

## [25.04.0] - 2025-04-03

### Added

- "More" tab with Pathfinder 1.0 and help links
- Related addresses table in address details view (tagged/all cluster addresses)
- Success notifications
- Plugin hooks for new Pathfinder, new message based update hook
- Display rate limiting period in settings

### Changed

- Moved Pathfinder 1.0 to "More" tab
- Numerous minor design patches and bug fixes
- Plugins in plugins folder need to be capitialized
- Improved the Makefile and build chain
- Keep transactions table closed on address selection

### Fixed

- App remains usable after network issue
- Trigger search automatically when using one of the examples on the landing page

## [24.01.5] - 2025-01-24

### added
- tag confidence indicator in tags list are now also colored.

### fixed
- tags list table in pathfinder overflowing on small screens.

## [24.01.4] - 2025-01-20

### fixed
- fixed some color issues in the dark theme

## [24.01.3] - 2025-01-20

### fixed
- to short address digest for unique search

## [24.01.2] - 2025-01-14

### fixed
- fixed missing categories in pathsearch (Pathfinder 1)

## [24.01.1] - 2025-01-10

### fixed
- incoorperated upstream fixes

## [24.01.0] - 2025-01-10

### Changed
- changed tagging appearance in Pathfind 2.0 now showing categories instead of labels
- include new tagpack 25.01.0 schema changes (tag_type)

## Added
- new tags list in Pathfinder 2.0 look and feel

## [24.11.0] - 2024-11-20

### Added
- Pathfinder 2.0 for transaction level tracing

### Changed
- Color scheme, side panel and user settings overhauled


## [24.06.0] - 2024-06-28

### Added
- precommit hook to set version automatically

### Changed

- better auto complete lib (needed for some plugins)

### Fixed

- Fixed loading eth address path

## [24.04.0] - 2024-04-05

### Changed

- Hard-coded color scheme mapping for tag categories.
- Removed duplicated (static) fields in block transaction table

### Fixed

- Fixed jumping to graph after loading gs file from landing-page
- Fixed button alignment in confirm dialog
- Fixed search with trailing zero
- Fixed overlapping addresses in search

## [24.02.1] - 2024-02-29

### Added

- Disabled style for switch knob

### Changed

- Keep custom color on tool icon on hovering

## [24.02.0] - 2024-02-29

### Added
- Added address path route functions in `Route.Graph`
- Added functions for date and time formatting to `View.Locale`
- Added `Update.Config` parameter to `PluginInterface.Update.update` and `updateByUrl`

## [24.01.1] - 2024-02-27

### Fixed

- Layering of property box (z-index)

## [24.01.0] - 2024-01-10
### Added
- beta support for the tron currency ([382](https://github.com/graphsense/graphsense-dashboard/issues/382))
- added supported tokens on statistic page ([382](https://github.com/graphsense/graphsense-dashboard/issues/382))
- added support for missing current exchange rates (for sync states before exchange rates where avail.)
- Allow for opening a node in new browser tab ([426](https://github.com/graphsense/graphsense-dashboard/issues/426))
- new setting to filter zero value transactions (often smart contract calls in ethereum)
- Italian translation
- add option to open address in new tab ([426](https://github.com/graphsense/graphsense-dashboard/issues/426))
### Changed
- improved viewport centering when adding new nodes to the graph ([421](https://github.com/graphsense/graphsense-dashboard/issues/421))
- keep browser table open when switching nodes ([422](https://github.com/graphsense/graphsense-dashboard/issues/422))
- improved display for nodes/edges with multi-currency transaction (token transaction) ([377](https://github.com/graphsense/graphsense-dashboard/issues/377))
- improved placing of popup dialogs ([407](https://github.com/graphsense/graphsense-dashboard/issues/407))
- open user profile on click only (instead of hovering)
- upgrade docker image to alpine:3.19
- add new color to highlighter on picking instead of updating existing coloring ([419](https://github.com/graphsense/graphsense-dashboard/issues/419))
### Fixed
- skip existing entities in path search ([429](https://github.com/graphsense/graphsense-dashboard/issues/429))
- Language settings get lost after login ([427](https://github.com/graphsense/graphsense-dashboard/issues/427))
- search parameter editable via keyboard ([428](https://github.com/graphsense/graphsense-dashboard/issues/428))
- fixed multiline node labels ([416](https://github.com/graphsense/graphsense-dashboard/issues/416))
- fix positioning of contextmenu, ([424](https://github.com/graphsense/graphsense-dashboard/issues/424))
- add total received address label type in graph configuration ([438](https://github.com/graphsense/graphsense-dashboard/issues/438))
- add history entries on url change ([431](https://github.com/graphsense/graphsense-dashboard/issues/431))
- preserve graph url when switching to other tab via sidebar ([403](https://github.com/graphsense/graphsense-dashboard/issues/403))
- also keep highlight color trashing in history ([434](https://github.com/graphsense/graphsense-dashboard/issues/434))
- allow changing search params with keyboard ([428](https://github.com/graphsense/graphsense-dashboard/issues/428))
- preserve propertybox table when switching things ([422](https://github.com/graphsense/graphsense-dashboard/issues/422))

## [23.09] - 2023-09-20
### Added
- new more user friendly landing page, statistics is now found in the left menu
- New setting to select in which timezone dates are show (user, UTC) [#408](https://github.com/graphsense/graphsense-dashboard/issues/408)
- User settings are now preserved in localStorage [#399](https://github.com/graphsense/graphsense-dashboard/issues/399)
- Api key field is now type password to enhance pw-manager integration [#409](https://github.com/graphsense/graphsense-dashboard/issues/409)
- Add links to blockexplorer on tx views [#381](https://github.com/graphsense/graphsense-dashboard/issues/381)
- Added context menu options to property boxes [#353](https://github.com/graphsense/graphsense-dashboard/issues/353)

### Changes
- improved handling plugin handling and code generation
- clear search after item was selected [#410](https://github.com/graphsense/graphsense-dashboard/issues/410)
- avoid inserting self referential neighbor links [#378](https://github.com/graphsense/graphsense-dashboard/issues/378)
- fixed undo history [#393](https://github.com/graphsense/graphsense-dashboard/issues/393)
- fixed search with space chars [#396](https://github.com/graphsense/graphsense-dashboard/issues/396)
- fixed show warning on close only if graph is dirty [#370](https://github.com/graphsense/graphsense-dashboard/issues/370)
- fixed nodes out of viewport on inserting long paths [#394](https://github.com/graphsense/graphsense-dashboard/issues/394)
- fixed text overlap on long entity labels [#406](https://github.com/graphsense/graphsense-dashboard/issues/406)
- fixed confusing large integers (satoshis, Wei) on csv export [#389](https://github.com/graphsense/graphsense-dashboard/issues/389) 
- fixed allow search for txhashes with leading 0x


## [23.06] - 2023-06-12
### Added
- Add address path link that allows importing an entire address path to the graph
- Coingecko contribution statement
### Changes
- set light mode as default
- update iknaio theme to match new CI
- Display all identifiers uniformly (shorted) [#386](https://github.com/graphsense/graphsense-dashboard/issues/386), [#385](https://github.com/graphsense/graphsense-dashboard/issues/385)
- Show confidence label instead of numeric level [#376](https://github.com/graphsense/graphsense-dashboard/issues/376)
- Fix min height of property box tables [#374](https://github.com/graphsense/graphsense-dashboard/issues/374)
- Fix resize behavior on graph centering [#388](https://github.com/graphsense/graphsense-dashboard/issues/388)
- Improved display of large numbers, added new setting [#383](https://github.com/graphsense/graphsense-dashboard/issues/383)

## [23.03] - 2023-03-28
### Added
- Actor browser to show actor details. [#369](https://github.com/graphsense/graphsense-dashboard/issues/369)
- Entities and Addresses can be liked to actors. [#369](https://github.com/graphsense/graphsense-dashboard/issues/369)
- added links to external tools (block explorers etc.) for addresses [#290](https://github.com/graphsense/graphsense-dashboard/issues/290)
- search for any category [#329](https://github.com/graphsense/graphsense-dashboard/issues/329)
### Changes
- Improved address display [#359](https://github.com/graphsense/graphsense-dashboard/issues/359)
- Improved currency value display [#371](https://github.com/graphsense/graphsense-dashboard/issues/371)

## [23.01] - 2023-01-30
### Added
- add plugin logout hook
- display error popup on address not found
- allow decoding of 0.4.5 and 0.4.4 gs files

### Changes
- make all tables initially unsorted (leverage responses order)
- hide table toolbar if no tools
- fix browser and footer transition
- lighten default node color
- fix alignment of new entities with anchors
- fix syncing links between entities on adding entities via url
- refresh table height on browser content load
- fix url navigation after invalid url, [#366](https://github.com/graphsense/graphsense-dashboard/issues/366)
- remove entity column from address tags table, [#306](https://github.com/graphsense/graphsense-dashboard/issues/306)
- fix highlighter layout
- improve node coloring in lightmode, [#348](https://github.com/graphsense/graphsense-dashboard/issues/348)
- improve proprietary tag label position
- improve highlighter, underline selected color, [#303](https://github.com/graphsense/graphsense-dashboard/issues/303)
- close highlighter by clicking somewhere, [#304](https://github.com/graphsense/graphsense-dashboard/issues/304)
- fix displaced labels in safari, [#361](https://github.com/graphsense/graphsense-dashboard/issues/361)
- fix [#367](https://github.com/graphsense/graphsense-dashboard/issues/367)
- improve messages
- fix link label background alignment
- rename neighbors column for account coins
- show token values in entity prop box
- disambiguate token currencies when converted
- display tokens on edge labels
- sticky table headers
- improve token values display in neighbors column, hide 0 values
- display tokens in neighbor tables
- show token txs table, create correct urls for links
- align total received/balance values
- display tokens in tx account table
- display tokens values in address prop box, display smart contract flag
- improve documentation of plugin development and hooks
- load address connections on deserializing
- dont jump to graph root url on deserializing
- allow plugins to show dialogs
- show "proprietary tag" label in tags table


## [22.11] - 2022-11-25
### Changes
- have address tags table initially unsorted, so server side sorting is effective
- improve search/autocomplete ux, [#362](https://github.com/graphsense/graphsense-dashboard/issues/362)
- fix concept loading message translation
- improve "not found" error message, [#336](https://github.com/graphsense/graphsense-dashboard/issues/336)
- remove "entity for address not found" message, if there is a "address not found" message already
- fix submit forms with enter
- fix translation of "search neighbors" statusbar message
- fix tag color assignment
- allow csv download of all tables, [#349](https://github.com/graphsense/graphsense-dashboard/349)
- performance improvements
- improve placing of plugin flags
- pre-select currency in graph config, [#355](https://github.com/graphsense/graphsense-dashboard/355)
- limit neighbor search depth, change default depth to 2, [#357](https://github.com/graphsense/graphsense-dashboard/357)
- fix min table height
- run npm install for plugins
- display stats timestamp in utc
### Added
- add icon to log messages
- merge plugin translations, remove unused strings with %, [#300](https://github.com/graphsense/graphsense-dashboard/300)

## [22.10] - 2022-10-10
### Added
- delete address, entities, links with DEL key #330
- show entity tags table on click on tags flag #334
- address shadow links
- option to show/hide address/entity shadow links #350
- automatically connect addresses #339
- display whether address is new and has no statistics yet calculated, #347
- plugin title hook
- plugin hooks for port in and out msgs
- show version number in statusbar

### Changed
- fix highlighter selecton on new/deserialize
- fix pick label from tag label search on annotation
- fix decoding null values in tagpack file
- hide entity links if there are address links, optionally show them  #352, #335
- load addresses one by one if entered in bulk in search #339
- show specific error message if eth address has no ext. txs #344
- reload statistics on navigating to stats page
- fix svg export
- switch instead of checkboxes
- trigger plugin newgraph hook before loading external file
- fix decoding empty deserialized graph
- plugin hook for new graph
- fix vertical table scrollbar
- table row styling improved
- fix missing optional tag pack fields, #343
- fix quotes in tag labels an yaml import/export

## [1.0.1] - 2022-08-26

### Added
- add favicon
- light mode, #315
- plugin hooks

### Changed
- fix loading ETH address from table
- local fontawesome, #338
- fix updating user tags table on annotating
- delete tag #337
- rename tag locked to proprietary tag
- warn before closing window
- stop highlighter by escape and clicking highlighting tool again, fix #324
- suppress errors on bulk address input, #326
- distinguish entity/address tag on root address tags, #332
- improve rendering performance
- fix search input matching result list for ETH (case insensitive)
- on deserialize, only load outgoing entity neighbors in bulk 

## [1.0.0] - 2022-07-13

Complete rewrite in [Elm](https://elm-lang.org).

## Added
- plugin architecture

## Removed
- entity tags
- export feature REST calls and audit log
- hints

## [0.5.2] - 2022-03-25
### Added
- Show number of tagged addresses and tag coverage
- Remove shadows on demand
- Highlight cluster defining tag in tags table
- Highlight category in graph category color
### Changed
- Reduce table page size for faster data loading
- Prepend ~ to estimated values in graph
- Improve neighbor table, see #248
- Fuzzy label search
- Reorder properties in address/entity box

## [0.5.1] - 2021-11-30
### Added
- View transactions between two entities #159 #226
- Remove links on demand #217
- Display rate limit in statusbar #173
- Bug fixes
### Changed
- Label search result view
- Draw edges in black on SVG export #229
- improve usability of tag dialog, #204
### Removed
- Tag coherence

## [0.5.0] - 2021-06-02
### Added
- Ethereum support #176
- Local address and entity tag tables
- Search neighbors by local entity tags
- Node coloring #158, #169
- Logout button
### Changed
- minor layout improvements
- Possibility to tag entities instead of notes
- display nodes with uncategorized tags darker #186
- highlight links on hovering over nodes #174
- show transaction value by default #175
- change names of properties of nodes #162, align table buttons with properties
- generate TITANIUM court report in browser
- make tag categories linked to certain URI
### Removed
- TITANIUM tag sharing options

## [0.4.5] - 2020-11-18
### Added
- 652bba6 add csv download to addresses table, link transactions table, address txs table
### Changed
- f9e3fb4 adapt to REST service v0.4.5, replace username/password by API key
- c343af2 make snapshot after loading gs file
- 936ccb5 fix x coord of layers after deserialization, fix #152
- a731f34 fix repositioning of entities when getting addresses in, fix #151, #149

## [0.4.4] - 2020-06-12
### Changed
- 09cfef6 keep node selected on move
- 550c0d9 don't zoom on selecting node
- a2a723c fix thousands seperator in property box
- 86be354 rewrite layout algorithm, fix #142
- d9fd723 query and show links between entities explicitly, fix #140
### Added
- a1883ba display tag coherence

## [0.4.3] - 2020-05-11
### Changed
- 15b0b7b fix message on found paths, #138
- 6647295 improve setting min/max in neighbor search
- 2146fc4 dont make nodes stuck on layers borders
- cbdc3e7 tremendously improve moving of nodes, #115
- f55f5c7 improve drag/drop and zooming of graph
- 9dda161 render entitys above links
- dcceba7 integrate taxonomies and concepts in legend, make legend items sortable, only show legend items for categories in graph, #120
- b0eb812 remove static pages (project website moved to github pages)
- 671321f fix undo, #137
- 58a732b include datatables translations, #125
- 9071ddc add more info to link prop box, fix currency switching, fix #85
- 39a842c add russian
- 13385aa fix import of tagpack yaml
- dad30bb add active field to user defined tag
- b98873a link transactions table, #85
- 9f50abc completed translation, #125
- 6fbb524 fix deserialize of zoom, #91
- a44519c show categories in prop box, hide abuses and categories if empty
- f9512d0 fix search neighbor by address
- d87c03b order addresses by active state, #98
- 6dc6c73 fix search for labels from 3 characters on
- 4bea99c grey out addresses which have not been used but been tagged, #98
- 1a65a28 improve moving of nodes, fix #115
- b9b6ce1 move label column next to entity/address id, #54
- 9f274da show user-defined labels in tag annotation search, #118
- 8de90c0 redesign search (append results)
- ae79a04 add tagpack creator on export, #118
- cc71239 redesign modal
- d1306be fix lastmod timestamp of tag, #118
- 7b773cf move same tagpack values to top level on export, #118
- c54dc96 update address color on tag annotation (#118), hide search results when clicking anywhere
- 3ae305a selectable source in tag annotation, #118
- ec7a047 load tags when annotating and prefill fields, #118
- 63c27ff reload categories/abuses after loading gs file, fix #129
- e61e54d remove browser history at all, fix #124
- f29566c clickable links, #85
- 60ab74e fix missing links between big entities after removing an address
- 5cbdd33 fix wrong cross-ledger linking of nodes, fix #127
- d3d8cbd multi select nodes, calculate node property sum (cross-ledger merge), fix #116
- 08a8b37 fix deep search address search
- b66854b fix env var injection
- 401a380 report export dialog, use generate_timestamp webservice, #121
- 4f9e7cd rename "add note" to "annotate", #118
- d5bc3ba add source to user defined label annotation, #118
- 5f78e54 add abuses to user defined label annotation, #118
- 3c6fd73 add category option to user defined label annotation, #118
- c48ecd8 show labels per row in neighbors table, fix a bug in neighbors search btw, closes #54
- b0289b0 generate PDF through titanium report webservice, closes #121
- d352a88 show abuses in tag table, on address node and in property box, closes #106
- 341c53e fix supported currencies in tags table
- da49b3a use standardjs to lint code, cleanup
- 58fe763 fix sorting of addresses by final balance
- 0b9150a generate report from stats, #121
- 4cdb7f6 more precise activity period, fix #108
- 18ac5c8 dashed entity border, fix #110
- 445bf38 collapsable tables, fix #109
- 4d847b9 smaller label size to not overlap with currency, fix #112
- 3207d20 dont strip whitespaces on input, fix #113
- ad06470 export address tags in tagpack, fix #119
- b3cc71c add user defined labels as tags, fix #118

## [0.4.2] - 2019-12-20
### Changed
- 83a8d37 adapt to cleaned up rest interface
- 693c0fa fix reload categories on new graph, fix #103
- 2290990 fix typo in stats
- daeb8e2 improve labeling: entities: label (category), notes override all. Position labels better in space + 1 linebreak, remove entity label options at all, fix #88
- 7079f8a fix wrong layerid addup, #102
- d1d76bf improve default color scheme
- 0941e5e improve labeling by tag, fix #99
- b2c7ac4 improve in/outgoing neighbors icons, fix #101
- 0cedb38 add button to head to dashboard directly from landing page, fix #93
- ddbb6da allow undefined currency in tag import (apply to all supported currencies then)
- e8d422e add titanium tag sharing schema for import/export, fix #97
- 4e15f12 import tagpack as tags, #97
- 04adb98 trim whitespaces on search input
- efcd7f0 add option for downloading tags as json
- cc8d228 configurable category colors, fix #73
- 6a6cc8b fix null currencies in tags table after neighbor search, fix #79
- 8129aed export rest calls as csv, fix #89
- e51a84d now that we have cookie based auth, download csv via link (=streaming), fix #44
- 05a51d4 authentication via cookies, #58
- c1df2bf show empty graph message, center graph, slice aspectratio, fix #84
- 6658ed9 improve footer, fix #80
- 360f38c export notes as tag pack, fix #64
- d025db9 add compression to js files
- 9655bda rename cluster to entity (everywhere), fix #92
- 7a7a369 skip searchNeighbors by num. adresses, fix #76
- 596d301 import/export user notes, fix #64
- 6e05ce6 load all numeral locales; fallback if locale cannot be found; overwrite thousands delimiter for german locale, fix #83
- 79036c4 lazy loading of app, related to #77
- a0fd990 improve offical landing page design
- 3af7178 add acknowledgements and logos to footer, use handlebars-template-loader
- 6e4f4e6 show stats on official landing page
- a054d1a performance improvement when moving nodes (dont redraw everything)
- eae27a1 increase searchDepth threshold, improve setting search params
- b400ecb hide search loading message and show error on search neighbors error

## [0.4.1] - 2019-06-28
### Changed
- 43776ec add license
- f7d13af increase table "small" size threshold being below 10000
- 2c51436 disable unsupported currencies in tags table, fix #69
- c82dab0 rename Exchanges to Exchange
- 7b5f05f add token injection for production build, improve readme
- 5a0b988 fix display fetch error in log
- d1556de remove darknet crawl category
- af31108 fix tag table, adapt to new rest model
- 63b04ec improve coloring
- 2c31f88 legend colors bigger
- 4e14a74 remove Exchanges category 
- 710a06c fix positioning of search dialog, #49
- 3e1b902 merge contextmenus (fix #66), add dedicated search dialog, prepare for id search (#49)
- 6d9823d download table as csv (without streaming) #44
- 96d0f42 improve node position after adding, fix #63
- fcc75a1 hide legend/config when clicking somewhere (deselecting)
- b1cfdf5 serialize current graph transformation, fix #29
- 3d1b53c link to tag uri if starts with http, fix #38
- e533372 keep table sorting after currency change, fix #45
- 292bfae fix loading address from addresses table to correct node
- 5afca09 search neighbors by category, #52, #50
- 2956a4f add search config params
- 195f1f7 format number of items in table
- 10cd02a expand neighbors or show table if too many
- a9ae992 expand/collapse/show table on click on addresses number
- 9b42e57 fix serializing/deserializing with version upgrade, #56
- cf55ef5 keep table open after adding node from it, fix #55
- 0455d39 partition store by keyspace, fix #56
- e19f1a5 fix scrollbar on landingpage and app layout
- 27985ca fix red search result list after error
- 2a66e38 put currency switch into navbar, fix #48
### Added
- be64fd0 show number of labels on statistics
- 1d463b3 add currency to cluster node label, fix #68
- 5bab9b9 configurable which keyspaces are supported 
- 65494e4 locale user config option
- 30581f7 use browser locale and timezone for number/date formatting
- ac4a309 add tooltips, fix #27
- 96822a1 add all nodes in table option, fix #59
- ad770f4 mark addresses/clusters in tables if present in graph, #59
- 6f3be3f zoom to new nodes, fix #60
- c3d3a73 highlight nodes in graph with same id on select, fix #61
- b3f4267 add address from tag table, show tag from tag table
- cfcb3f5 label search + adapt to new rest model, fix #47
- 5003e45 add search for neighbors by id, #49
- 6880319 add actor category legend, fix #19
- 752d82d flatten svg styles to allow for export svg, fix #23
- c7d64ea search tables, fix #41
- d388a47 show message if client sorting/filtering is not possible because of size, fix #42
- 15f3e81 add commandline webtoken, #58
- 572fda9 serialize dragging, make undoable, #14
- d19b915 add hints to nav buttons, fix layout
- 23c8590 undo/redo graph changes, #14
- e381450 move nodes improved, #10
- b0ece2e move clusters on x-axis
- 9fb053e add status bar search message, #50
- 296b720 show number of visible addresses in cluster footer, fix #51
- 0f2ce48 add expandable threshold, #52
- a179a50 collapse cluster (remove its addresses), fix #40
- 4cdc49f sortable cluster addresses, #52
- e5459e4 add simple contextmenu, #52
- 82d4b49 search for block, block view, block transactions table, #26
- dda020a search for transactions, #26
- 7e9babb add import of multiple addresses, retrieve address on enter (not waiting for autocompletion), fix search error handling, #24
- 652f741 add button for blank graph, add dirty flag, prompt before loading graph from file or blank graph, fix #43
- 5ad693c add service worker for caching requests in dev mode (for developing offline/not connected to the backend)

## [0.4.0] - 2019-02-01
### Changed
- Complete redesign and reimplementation from scratch on top of Webpack, ES6 and TailwindCSS
- Responsive layout
- Adapt to version 0.4 of Graphsense REST service
- Visualize transaction flow from left to right (in-degree to out-degree)
- Boxes instead of bubbles 
- Merge cluster and address graph views
- Integrate data tables in graph view 
- Infinite scrolling on tables (leveraging paging in the backend)
- Remove block view
- Restrict autocomplete results (addresses only)
- Collapse property box if no node is selected
### Added
- Support multiple keyspaces (cryptocurrencies)
- Show statistics for each cryptocurrency on the landing page
- Search bar on graph view (load more addresses)
- Data tables for incoming/outgoing neighbors of address/cluster
- Show number of neighbors per node and in property box
- Show number of addresses per cluster node
- Node label switch (id, tags, category, ...)
- User-defined notes per node
- Coloring of nodes based on tags, notes and categories
- Loading indicators
- Logs and error messages (collapsable)
- Pan and zoom
- Save and restore the application state to/from file
- Landing page footer and couple of informational static pages 
- Dockerfile for production deployment
