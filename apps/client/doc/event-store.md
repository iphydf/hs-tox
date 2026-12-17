---
title: Sync Events in the Database
authors: iphydf
first_proposed: 2026-12-06
last_revision: 2026-12-06
state: DRAFT
---

Keeping account sync events in the database, with only a small index of them in
memory.

# Objective

A linked profile stores every account sync event in memory twice: as received
bytes and as decoded values. Chat threads built from those events retain the
decoded events too. On the phone, a linked profile with 62,460 events (11.5 MB
wire size) has a GHC heap of 150-175 MB. In a desktop copy of the start-up
path, the store alone uses about 76 MB of live data and grows with every
message.

We will keep the events in the database. Memory keeps an index of what the
sync protocol needs (IDs, graphs, ranks, heads and gaps), the newest page of
each conversation, and the state derived from the events. Event bytes are read
from the database when something needs them: a peer asking for events, a chat
scrolled back, or the start-up.

The goals are:

1.  About a hundred bytes of memory per stored event, not over a kilobyte.
2.  No database reads on the UI thread. The chat views must stay as smooth as
    they are now.
3.  Database and index must not diverge after a crash.
4.  Catching up a device across thousands of events must use a few batched
    queries rather than a query per event.
5.  Tests run the real database-backed store.

Non-goals:

- Wire protocol changes. Existing message formats and payloads remain unchanged.
- The remaining heap (about 60 MB on the phone not yet attributed). We explain
  how to measure this below, but this design does not address it.
- Messages and group entries for own profiles, which already page from SQLite.

# Background

`Tox.Sync.Store.EventStore` (hs-toxsync) has two copies of each event: the
decoded `Event` and the bytes. Per graph, it also has:

- IDs in arrival order;
- the heads;
- the parents of all events (`referenced`);
- events waiting for a parent and missing-parent gaps;
- the lowest rank.

Each 32-byte ID is a separate pinned `ByteString`.

Callers:

- `Tox.Sync.Session.answer` answers `Want` (up to 64 IDs) and `History` (up to
  500 ancestors) with the stored bytes.
- `Tox.Sync.Replica` (linked device) and `Tox.Client.Home` (account home
  profile) insert new events and inspect newly decoded events.
- `Tox.Sync.Account.accountOf` folds all events of the account graph by rank.
  `applyEvent` must see them in rank order: the last writer wins. An older page
  of the account graph means folding all of them again.
- `Tox.Client.Thread` builds each linked conversation in display order, with
  all its decoded events in `threadOrder`, and maps over all of history:
  effective times, sent and delivered messages, calls, files, answers.
  `Tox.Client.Update` gets the shown window and the unread count from it. On
  every update, it looks for files to fetch in every thread.
- `Tox.Client.Home` builds `homeMarks`, `homeLatest` and `homeClock` from all
  stored events at the start. `Tox.Client.Recording` searches a graph by rank
  for messages from before we were the home.
- `Tox.Client.Changes` turns new events into `EventAdded` rows.

`HTox.Store` writes changes in a separate thread (`writing`), one transaction
per batch. `using` writes everything queued before a read. Reads always see
everything saved. Tox never acts on something we haven't stored: commands to
Tox wait for `written`. `sync_events` has `(profile, id, rank, bytes)`.
`load` reads all bytes of a profile and inserts them into a new store one by
one, hashing and decoding each.

Two reads already happen on the UI thread:

- `Store.older`, the page before the open chat of an own profile, runs in the
  scroll handler. Its `using` first writes the whole queue.
- `app` starts the hub and loads every profile on the UI thread during
  creation. `restart` repeats this on tap, and switching to an offline profile
  also loads on tap.

# Requirements

- Must: the in-memory index answers everything pure code asks during an update:
  `member`, heads, gaps, frontier, lowest rank, graph and rank of an ID.
- Must: store no event bytes in memory except the newest page per conversation,
  the visible page in the open chat and events added in the current update.
- Must: no database read on the UI thread, including the two above.
- Must: treat the database as authoritative and rebuild the index from SQLite
  on start-up.
- Must: a `Want` of 64 events is one query; a `History` of 500 ancestors is
  one query.
- Must: the same `Session` messages for the same store as now. The wire
  protocol doesn't change.
- Must: nothing in memory grows with history but the index.
- Should: start-up doesn't hash or decode the events of conversations.
- Should: one schema version for the whole change.

Scale: the measured linked profile contains 62,460 events across 7 groups and
18 friend chats. In the heap census, roughly 26,000 events are `ReadUpTo`
entries in the account graph. A busy account adds thousands daily.

# Design Ideas

## The index

We map event IDs to graph ID and rank:

```haskell
data Indexed = Indexed { indexedGraph :: GraphId, indexedRank :: Word64 }

data EventStore = EventStore
  { indexed :: Map ShortId Indexed
  , heads   :: Map GraphId [EventId]
  , waiting :: Map EventId (Set EventId)
  , gaps    :: Map GraphId (Map EventId [EventId])
  , lowest  :: Map GraphId Word64
  , added   :: [(EventId, Event, ByteString)]
  , count   :: Int
  , byteCount :: Int
  }
```

- IDs inside the index as `ShortByteString`. These aren't pinned, and need no
  `ByteString` header or `PlainPtr` each. Events share their graph IDs: the
  start-up looks each one up in the graphs it has already.
- Drop `referenced`: a newly added event is not a head when an existing event
  already lists that ID as a parent, which means the child is in `waiting`.
- `gaps` keeps the missing parents of the events at a gap. `Replica` asks for
  those without the decoded event.
- `added`: decoded events and raw bytes added during the current update.
  `insert` and `create` append here, and every update clears `added` first.
  `changes` persists only `added`, while `Replica`, `Home` and threads read new
  events from `added` instead of `lookupEvent`.
- Remove `lookupEvent` and `eventBytes`. Callers read content from `added`,
  loaded thread pages or database reads (below).

By our estimate, an event costs about 140 bytes in the index (a map node, the
ID, the graph and rank): about 9 MB for 62,460 events instead of 76 MB. The
load bench (`Load.hs`) will measure it before we change the app.

## The database

We add index and query columns to `sync_events` and store parent links in
`sync_parents`:

```sql
ALTER TABLE sync_events ADD COLUMN graph BLOB;
ALTER TABLE sync_events ADD COLUMN kind INTEGER;
ALTER TABLE sync_events ADD COLUMN time INTEGER;
ALTER TABLE sync_events ADD COLUMN effective INTEGER;
ALTER TABLE sync_events ADD COLUMN refers BLOB;
CREATE TABLE sync_parents
  (profile INTEGER NOT NULL, child BLOB NOT NULL, parent BLOB NOT NULL,
   PRIMARY KEY (profile, child, parent));
CREATE INDEX sync_parents_by_parent ON sync_parents (profile, parent);
CREATE INDEX sync_events_by_graph ON sync_events (profile, graph, rank);
CREATE INDEX sync_events_by_refers ON sync_events (profile, refers);
CREATE INDEX sync_events_by_time ON sync_events (profile, graph, time);
```

- `kind`: content tag used for marks, unread counts and files.
- `effective`: display timestamp, computed as the maximum timestamp across the
  event and all ancestors. SQLite uses `effective` to return pages in display
  order. `apply` computes this column (below) rather than the update loop.
- `refers`: the event that a `Sent`, `Delivered`, `FileEnded`, `FileAnswered`
  or `CallEnded` is about. Pages bring the delivery marks, file ends and call
  ends of their messages with them.
- `EventAdded` includes these fields. `apply` inserts the event and parent rows
  inside the batch transaction.
- The migration adds the new columns and `sync_parents`. On the first start
  afterwards, the reader thread backfills rows where `graph IS NULL` in batches
  of 1,000 rows per transaction. Reads block until backfill finishes while
  writes proceed between batches. Any event saved before parent backfill has
  `effective` raised once parents are filled. Batches are idempotent, so a
  mid-migration crash resumes on the next start.

## Reads

All event byte reads run on a dedicated reader thread per database, never on
the UI thread. Pure code requests a read via a command. The reader executes the
query inside `using` to see all prior queued writes and returns a result event.

- `ReadEvents peer ids`: handles `Want` with a single `WHERE profile = ? AND id
  IN (...)` query for up to 64 IDs. The response preserves the requested order,
  and queued reads for the same peer merge into a single query.
- `ReadHistory peer graph before limit`: handles `History` using a single
  recursive query over `sync_parents`. Results are ordered newest-first by rank
  and ID up to `limit`, matching `ancestors`:

  ```sql
  WITH RECURSIVE up (id, rank) AS (
    SELECT p.parent, e.rank FROM sync_parents p JOIN sync_events e ON ...
      WHERE p.profile = ? AND p.child IN (...)
    UNION
    SELECT p.parent, e.rank FROM up JOIN sync_parents p ON p.child = up.id ...
    ORDER BY 2 DESC, 1 DESC LIMIT ?)
  SELECT e.id, e.bytes FROM up JOIN sync_events e ... WHERE e.graph = ?
  ```

  SQLite takes rows from the queue of a recursive query in `ORDER BY` order.
  The limit then stops at the same ancestors as now. IDs are all 32 bytes, and
  SQLite compares blobs byte by byte, so ties in rank break the same way.

  A peer can send an event with parents in another graph: `insert` doesn't
  check. `ancestors` walks into those too, and `answer` filters by graph after
  the limit, so such parents use up the limit now. The query does the same,
  on purpose: it gives the same answer in every case. Filtering inside the
  walk would change the answer for those events, and that's a separate
  decision.
- `ReadPage graph before n`: runs when a linked chat scrolls back (replacing
  direct `WantEarlier` to the home). This query returns a page ordered by
  `(rank, effective, id)` along with referencing events. If SQLite has no older
  rows, we query the home as before.
- `ReadAccount`: folds the account graph by rank in 1,000-row batches without
  retaining raw events (below).
- `Store.older` moves to the reader too. The scroll handler only fires the
  event.

The answers to a peer go out when the read comes back, so live events can
overtake them. That's fine already: a device adds events in any order and keeps
gaps until their parents come.

## Writes and crashes

Write ordering remains unchanged. Updates mutate the in-memory index and queue
database changes, which the writer commits in a single transaction. Outgoing
Tox and peer commands wait for `written`.

- SQLite is the source of truth. No external peer observes an event before
  commit because home and device sends are commands and peer reads run through
  `using`.
- A crash before commit drops only in-memory events. On the next session, our
  heads differ so the home resends missing events. Locally created events never
  left the device.
- An event row and its parent rows go in one transaction. The index rebuilt
  from them is the index of the last write.
- The start-up builds the index from the database alone, so there is nothing
  to reconcile.

## Effective times

The effective time of an event is the latest time of the event and all its
ancestors. Going down from parent to child, it never goes back.

- `apply` writes the latest of the event time and the parents' effective
  times.
- Filling a gap (an ID in `waiting`) adds a new ancestor for descendant events.
  `apply` runs a recursive update down `sync_parents` to raise descendant
  `effective` timestamps to at least the new ancestor timestamp. The traversal
  stops at events that already have a later timestamp because deeper
  descendants are already late enough.
- The update marks threads belonging to graphs with filled gaps so those pages
  reload from SQLite after commit. Today `threadAdded` rebuilds the thread in
  the same situation.
- Live events usually have current heads as parents. Threads cache effective
  times for heads so updates order live events in memory. `apply` uses the same
  parents and computes the same timestamp. If a parent is missing from memory,
  we mark the thread for reload.

## Start-up

Profiles load on a loading thread, never on the UI thread. Until the shown
profile is loaded, the app shows a start screen. `switch` and `restart` load
the same way. The migration's fill doesn't hold up the start: it runs on the
reading thread.

Start-up reads these for each linked profile, without hashing or decoding:

1.  Read event IDs, graph IDs and ranks.
2.  Find heads: events not listed as a parent in `sync_parents`.
3.  Gaps: missing parents and the events that list them.
4.  The lowest rank per graph.
5.  Load the newest page per conversation plus referencing events, then decode
    them into the thread.
6.  The account state, folded from the account graph in batches.

An account home builds the same index. SQLite queries compute `homeLatest`
(newest incoming message per graph) and `homeClock` (latest timestamp).

## Marks and earlier messages

Nothing here grows with history.

- `homeMarks` goes. Before the home records a mark (`Sent`, `Delivered`,
  `FileEnded`, `CallEnded`), it checks for one of that kind about the same
  event: in memory for events of the pages, with a read (`refers` and `kind`)
  for others. Marks waiting for that read stay in a small set until it comes
  back, so the home never asks twice.
- `Recording.matching` becomes a query by graph and time (`sync_events_by_time`
  within a one-second window). Earlier message recording waits for this read
  just like it waits for Tox today.

## Chat threads

A `Thread` retains a window of recent events. This window spans back to the
oldest visible chat entry, or further when older pages are loaded in the open
chat.

- Closing a chat trims the thread window back to the newest page, matching how
  own profiles trim messages.
- Marks: sent, delivered, file ended, answered, call ended. Each comes after
  its event, and windows end at the newest event. So pages need no `refers`.
- `threadEffective` keeps effective times for the window. A new event has
  heads as parents, so that's enough to order it.
- Unread counts: the window never evicts messages after the read rank since
  linking. The thread counts unread messages directly, so a long unread backlog
  remains in memory until read.
- `threadWrote` derives the latest member names from the active window.
- Files to fetch come from the windows too. A file older than every window
  waits until the chat pages back to it.
- Scrolling back reads older entries from the window first, then pages from
  SQLite via `ReadPage`. We query the home only when SQLite has no older rows.

## Account state

`applyEvent` stays order-dependent. Older pages of the account graph come only
while a new device fills its history. For those, the update asks for
`ReadAccount`, and the reader folds the graph from the database. The update
then applies the events added since it asked. Until then the account state
stays as it was.

## Serving a device that catches up

A device catching up sends `Summary`, then a `Want` of 64 IDs for each chunk of
missing heads, then `History` for older pages. Each `Want` is one query of up
to 64 rows. The reader joins the `Want`s waiting for the same peer. Each
`History` is one recursive query. A catch-up of 5,000 events is about 80
queries, all on the reader thread, and the answers go out in `Events` of at
most 64 KB as now.

## Tests

The tests run the real store: `HTox.Store` on SQLite, with
`Tox.Client.update` and the commands run as in the app. Most use `:memory:`,
like `StoreSpec` now. Tests that open the database again use a file in a
temporary directory.

- Index from the database: add events in random orders (with gaps, history
  pages, duplicates), write them, open the database again, and compare the
  index with the one in memory. A QuickCheck property.
- Crash: queue changes, drop the queue without writing, open again. The index
  is that of the last write. A session with a test home brings the missing
  events back.
- `Want` and `History`: the answers from the database equal those of the
  current `Session.answer` over the same events, for random graphs, including
  the limit and ties in rank. A property against the old store, kept in the
  tests as the reference.
- Catch-up: a home with 5,000 events serves a new device; we count the
  queries (a counting wrapper around the connection).
- Paging: scrolling a linked chat back reads pages in display order with their
  marks. It asks the home only when the database has nothing older.
- `History` again, with several graphs, parents in other graphs, ties in rank
  and a limit that cuts through a tie.
- Effective times: the same events added children first and parents first
  (and in random orders) give the same `effective` column and the same page
  order.
- No drift: after any random sequence of updates, unread counts equal a
  recount from the database, and marks equal a recount too (never two of one
  kind about one event). `added` is empty at the start of each update.
- Memory: 10,000 updates on a test executable with `-T`; live bytes per event
  after a major collection (copying collector) stay under a bound.
- Migration: backfill new columns on an existing database with events,
  including recovery after a mid-migration crash.
- Threads: no read on the UI thread. Hatter calls the app in bound threads,
  and the app's own threads aren't bound, so `using` checks for a bound
  thread. The app logs such a read; the tests make it throw, and read in a
  bound thread to check that it does.

The hs-toxsync tests keep testing the index alone (pure), against the
conformance suite's store cases.

## Measuring afterwards

- Desktop: compare live bytes in `Load.hs` before and after using the copying
  collector on the same 62,000 events.
- Phone: the same A/B as for the nursery: both APKs on iphy_toxxi, 60 s on the
  chat list, `dumpsys meminfo`, alternating, two runs each. If the phone
  follows the bench, "Unknown" falls by about 65 MB.
- The rest of the heap: `-hT` censuses stop when the app is idle, and they
  count pinned memory differently by collector, so we won't use them. A
  debug build gets a "census now" action on the debug screen
  (`requestHeapCensus`, then a major collection), so the census comes when we
  ask. To see which objects hold the memory, we run the terminal hTox with
  profiling on desktop on a copy of the profile's database: `-hy` by type and
  `-hr` by retainer.
- Jank: run an A/B scroll test with gfxinfo to verify SQLite paging does not
  reintroduce jank.
- Start-up: record profile load and backfill durations on the debug screen and
  in logs. On the phone, measure normal start-up before and after plus the
  first post-migration start using the real keystore-encrypted database. On
  desktop, `Load.hs` benchmarks a 62,000-event database built via `HTox.Store`.
  Start-up must not regress.
- Cross-client test: no automated test runs the Haskell linked device against
  toxxi as home yet. Before finishing, run a lab toxxi instance (separate data
  directories) as home and terminal hTox as linked device on a fresh database.
  Pair both clients, write 5,000 events from home, verify sync, restart hTox
  and re-verify, scroll back and send a message from hTox. This script lives
  outside this repository because the script names another client.

## Stages

We ship one schema version across five stages. Every stage lands with green
tests, a phone check and measurements before starting the next stage.

1.  The index, as `Tox.Sync.Index` in hs-toxsync beside the store. Properties
    check heads, gaps, frontier, lowest rank and `member` against the store
    for random insert orders. The load bench measures it against the store.
    No app change, no phone.
2.  The schema (all columns, `sync_parents`, the fill), the reader thread, and
    `ReadEvents` and `ReadHistory` with the property against the old
    `Session.answer`. The first build that migrates: hTox's data gets backed up
    on the phone before it goes on. Phone: syncs as before, start-up times.
3.  `Store.older` and profile loading off the UI thread, with the start screen.
    This alone fixes the reads on the UI thread we have now. Phone: start-up
    times, and scrolling back in a chat of an own profile.
4.  Threads by page, with effective times from the database. Phone: memory and
    jank A/B.
5.  Reads for the account fold, marks and `matching`, queries for the home,
    and the index in place of the store (no bytes, no decoded events). Phone:
    the memory A/B against the numbers from stage 1; then the test against
    toxxi.

Stage 5 covers linked devices only. A home keeps its events in memory for
now: no home we run has much history, so the index would free nothing yet.
Without the events, recording would need reads for:

- The events of messages since we became the home.
- The marks of an event.
- The events of messages from before we were the home. We search for these
  again after every start. Storing them would save that search, but needs a
  new schema version.

# Alternatives Considered

## Doing nothing

The heap grows by about a kilobyte per event, so a busy account adds megabytes
a day, and the start-up hashes and decodes every event. On the phone, Android
kills big apps in the background first.

## Smaller events in memory

Storing `ShortByteString` IDs and raw bytes (decoding on demand) saves about
half the memory. Heap usage still grows with history and threads still retain
every decoded event.

## The whole store in SQL

Running membership, head and gap checks as SQL queries would block the pure
update loop on SQLite for every incoming event, including UI taps. Keeping the
index in memory costs only about 140 bytes per event.

## Compact regions

`GHC.Compact` keeps data away from the collector. It can't take pinned
`ByteString`s, and it would still have every event.
