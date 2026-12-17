---
title: Sync Events in the Database
authors: iphydf
first_proposed: 2026-12-06
last_revision: 2026-12-06
state: DRAFT
---

Storing account sync events in the database while keeping only a small index in
memory.

# Objective

Currently, a linked profile stores every account sync event in memory twice:
once as the received bytes and once as a decoded value. The chat threads built
from those events also retain the decoded events. On the phone, a linked profile
with 62,460 events (11.5 MB wire size) ends up with a GHC heap of 150-175 MB. In
a desktop copy of the start-up path, the store alone uses about 76 MB of live
data, and it grows with every message.

This design proposes to store sync events in the database instead. In memory, we
will only keep an index of what the sync protocol needs (IDs, graphs, ranks,
heads, and gaps), the newest page of each conversation, and the state derived
from the events. We will read event bytes from the database only when something
needs them, such as when a peer requests events, when scrolling back in a chat,
or during start-up.

The goals of this change are:

1.  Memory usage should be about a hundred bytes per stored event, instead of
    over a kilobyte.
2.  There must be no database reads on the UI thread, and the chat views must
    stay as smooth as they are now.
3.  The database and the in-memory index must not diverge after a crash.
4.  Catching up a device across thousands of events must use a few batched
    queries rather than a query per event.
5.  Tests must run against the real database-backed store.

The following are non-goals:

- Wire protocol changes. Existing message formats and payloads stay unchanged.
- The remaining heap (about 60 MB on the phone that is not yet attributed). We
  explain how to measure this below, but this design does not address it.
- Messages and group entries for own profiles, which already page from SQLite.

# Background

`Tox.Sync.Store.EventStore` (in hs-toxsync) currently stores two copies of each
event: the decoded `Event` and the raw bytes. For each graph, it also stores:

- event IDs in arrival order
- the heads
- the parents of all events (`referenced`)
- events waiting for a parent and missing-parent gaps
- the lowest rank

Each 32-byte ID is stored as a separate pinned `ByteString`.

The store is used by the following callers:

- `Tox.Sync.Session.answer` answers `Want` (up to 64 IDs) and `History` (up to
  500 ancestors) using the stored bytes.
- `Tox.Sync.Replica` (for a linked device) and `Tox.Client.Home` (for an account
  home profile) insert new events and inspect newly decoded events.
- `Tox.Sync.Account.accountOf` folds all events in the account graph by rank.
  `applyEvent` must see them in rank order, because the last writer wins. This
  means that receiving an older page of the account graph requires folding all
  of its events again.
- `Tox.Client.Thread` builds each linked conversation in display order. It keeps
  all decoded events in `threadOrder`, and it also keeps maps covering the
  entire history (effective times, sent and delivered messages, calls, files,
  and answers).
  `Tox.Client.Update` reads the visible window and the unread count from it, and
  on every update it looks for files to fetch in every thread.
- `Tox.Client.Home` builds `homeMarks`, `homeLatest`, and `homeClock` from all
  stored events at start-up. `Tox.Client.Recording` searches a graph by rank for
  messages from before we became the home.
- `Tox.Client.Changes` turns new events into `EventAdded` rows.

`HTox.Store` writes changes on a separate thread (`writing`), using one
transaction per batch. Calling `using` writes everything currently queued before
performing a read, so reads always see everything that has been saved. Commands
to Tox wait for `written`, which means Tox never acts on something we haven't
stored yet. The `sync_events` table has columns `(profile, id, rank, bytes)`.
`load` reads all bytes for a profile, inserts them into a new store one by one,
and hashes and decodes each event.

Two database reads already happen on the UI thread:

- `Store.older` loads the previous page of the open chat for an own profile and
  runs directly in the scroll handler. Because it calls `using`, it also flushes
  the entire write queue first.
- `app` starts the hub and loads every profile on the UI thread during
  creation. `restart` does the same on tap, and switching to an offline profile
  also loads on tap.

# Requirements

Requirements for the solution:

- The in-memory index must answer everything that pure code queries during an
  update, i.e. `member`, heads, gaps, frontier, lowest rank, and the graph and
  rank of an ID.
- We must not store event bytes in memory, except for the newest page per
  conversation, the visible page in the open chat, and events added in the
  current update.
- There must be no database reads on the UI thread, including the two existing
  ones described above.
- The database must be the source of truth, and the index must be rebuilt from
  SQLite on start-up.
- A `Want` of 64 events must be served by a single query, and a `History` of 500
  ancestors must also be a single query.
- `Session` must produce the same messages for the same store as before, and it
  must not change the wire protocol.
- Nothing in memory other than the index may grow with history.
- Start-up should not hash or decode conversation events.
- The whole change should use a single schema version.

For scale, the measured linked profile contains 62,460 events across 7 groups
and 18 friend chats. In the heap census, roughly 26,000 of those events are
`ReadUpTo` entries in the account graph. A busy account adds thousands of events
per day.

# Design Ideas

## The index

We will map each event ID to its graph ID and rank:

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

- IDs inside the index are stored as `ShortByteString`. These are not pinned and
  do not need a separate `ByteString` header or `PlainPtr` each. Events also
  share their graph IDs, because start-up looks each one up among the graphs it
  has already seen.
- We will drop `referenced`. A newly added event is not a head if an existing
  event already lists its ID as a parent, which means that child is already in
  `waiting`.
- `gaps` stores the missing parents of the events at each gap, so `Replica` can
  request them without needing the decoded event.
- `added` holds the decoded events and raw bytes added during the current
  update. `insert` and `create` append to it, and every update clears `added`
  first. `changes` persists only `added`, while `Replica`, `Home`, and threads
  read new events from `added` instead of calling `lookupEvent`.
- We will remove `lookupEvent` and `eventBytes`. Callers will read event content
  from `added`, from loaded thread pages, or through database reads (described
  below).

We estimate that each event costs about 140 bytes in the index (a map node, the
ID, the graph, and the rank), which comes to about 9 MB for 62,460 events
instead of 76 MB. We will measure this with the load benchmark (`Load.hs`)
before changing the app.

## The database

We will add index and query columns to `sync_events` and store parent links in a
new `sync_parents` table:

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

- `kind` is a content tag used for marks, unread counts, and files.
- `effective` is the display timestamp, computed as the maximum timestamp across
  the event and all of its ancestors. SQLite uses `effective` to return pages in
  display order. It is computed by `apply` (see below) rather than in the update
  loop.
- `refers` identifies the event that a `Sent`, `Delivered`, `FileEnded`,
  `FileAnswered`, or `CallEnded` event is about. Pages include the delivery
  marks, file ends, and call ends for their messages.
- `EventAdded` includes these fields. Inside the batch transaction, `apply`
  inserts both the event row and its parent rows.
- The migration adds the new columns and `sync_parents`. On the first start-up
  afterwards, the reader thread backfills rows where `graph IS NULL` in batches
  of 1,000 rows per transaction. Reads block until the backfill finishes, while
  writes can proceed between batches. If an event is saved before its parents
  are backfilled, its `effective` timestamp is raised once those parents are
  filled in. Because the batches are idempotent, if the app crashes
  mid-migration, the backfill simply resumes on the next start-up.

## Reads

All reads of event bytes will run on a dedicated reader thread per database, and
never on the UI thread. Pure code requests a read by returning a command. The
reader then executes the query inside `using` (so it sees all previously queued
writes) and returns a result event.

- `ReadEvents peer ids` handles `Want` with a single
  `WHERE profile = ? AND id IN (...)` query for up to 64 IDs. The response
  preserves the requested order, and queued reads for the same peer are merged
  into a single query.
- `ReadHistory peer graph before limit` handles `History` using a single
  recursive query over `sync_parents`. Results are ordered newest-first by rank
  and ID up to `limit` (same order as `ancestors`):

  ```sql
  WITH RECURSIVE up (id, rank) AS (
    SELECT p.parent, e.rank FROM sync_parents p JOIN sync_events e ON ...
      WHERE p.profile = ? AND p.child IN (...)
    UNION
    SELECT p.parent, e.rank FROM up JOIN sync_parents p ON p.child = up.id ...
    ORDER BY 2 DESC, 1 DESC LIMIT ?)
  SELECT e.id, e.bytes FROM up JOIN sync_events e ... WHERE e.graph = ?
  ```

  SQLite pops rows from the queue of the recursive query in `ORDER BY` order, so
  the limit stops at the same ancestors as before. All IDs are 32 bytes and
  SQLite compares blobs byte by byte, so ties in rank are broken the same way.

  Note that a peer can send an event with parents in another graph, because
  `insert` doesn't check for that. `ancestors` walks into those parents too, and
  `answer` filters by graph only after applying the limit, so such parents
  currently count towards the limit. The query deliberately does the same, so
  that it returns the exact same answer in every case. Filtering inside the walk
  would change the result for those events, which is a separate decision.
- `ReadPage graph before n` runs when scrolling back in a linked chat. This
  replaces the direct `WantEarlier` request to the home. This query returns a
  page ordered by `(rank, effective, id)` and its referencing events. If SQLite
  has no older rows, we query the home as before.
- `ReadAccount` folds the account graph by rank in 1,000-row batches without
  retaining the raw events (see below).
- We will also move `Store.older` to the reader thread, so the scroll handler
  only needs to fire the event.

Because responses to a peer are sent when the read completes, live events can
overtake them. This is already fine, since a device accepts events in any order
and tracks gaps until their parents arrive.

## Writes and crashes

Write ordering does not change. Each update modifies the in-memory index and
queues database changes, which the writer commits in a single transaction.
Outgoing Tox and peer commands wait for `written`.

- SQLite is the source of truth. No external peer can observe an event before it
  is committed, because home and device sends are commands, and peer reads run
  through `using`.
- If we crash before a commit, only in-memory events are lost. In the next
  session, our heads will differ, so the home will resend any missing events.
  Locally created events will never have left the device.
- We insert each event row and its parent rows in the same transaction. This
  ensures the rebuilt index matches the state after the last write.
- Start-up rebuilds the index from the database alone, so there is nothing to
  reconcile.

## Effective times

The effective time of an event is the maximum timestamp of the event and all of
its ancestors. Moving from parent to child, it never decreases.

- When inserting an event, `apply` writes the maximum of the event timestamp and
  the effective times of its parents.
- Filling a gap (an ID in `waiting`) introduces a new ancestor for existing
  descendant events. `apply` runs a recursive update down `sync_parents` to
  raise descendant `effective` timestamps to at least the timestamp of the new
  ancestor. The traversal stops at any event that already has a later
  timestamp, because its deeper descendants are already at least that late.
- The update marks threads belonging to graphs with filled gaps so that their
  pages are reloaded from SQLite after the commit. Currently, `threadAdded`
  rebuilds the thread in the same situation.
- Live events usually have current heads as their parents. Threads cache the
  effective times of the heads so that updates can order live events in memory,
  and `apply` computes the same timestamp from the same parents. If a parent is
  missing from memory, we mark the thread to be reloaded.

## Start-up

Profiles will load on a loading thread, never on the UI thread. Until the active
profile finishes loading, the app displays a start screen. `switch` and
`restart` will load profiles the same way. The migration backfill does not block
start-up, because it runs on the reader thread.

For each linked profile, start-up performs the following reads without hashing
or decoding:

1.  Read the event IDs, graph IDs, and ranks.
2.  Find the heads (events not listed as a parent in `sync_parents`).
3.  Find the gaps (missing parents and the events that reference them).
4.  Read the lowest rank per graph.
5.  Load the newest page per conversation and its referencing events, then
    decode them into the thread.
6.  Fold the account state from the account graph in batches.

An account home builds the same index. SQLite queries compute `homeLatest` (the
newest incoming message per graph) and `homeClock` (the latest timestamp).

## Marks and earlier messages

Nothing in this section grows with history.

- We will remove `homeMarks`. Before the home records a mark (`Sent`,
  `Delivered`, `FileEnded`, or `CallEnded`), it checks whether a mark of that
  kind already exists for the same event. For events in the loaded pages, it
  checks in memory, and for all others it requests a read by `refers` and
  `kind`. Marks waiting on that read stay in a small set until the result
  returns, so the home never asks twice.
- `Recording.matching` becomes a query by graph and time using
  `sync_events_by_time` within a one-second window. Recording earlier messages
  waits for this read, just as it already waits for Tox today.

## Chat threads

A `Thread` keeps a window of recent events. This window reaches back to the
oldest visible chat entry, or further when older pages have been loaded in the
open chat.

- Closing a chat trims the thread window back to the newest page. This is the
  same as how own profiles trim their messages.
- We trim open chats with more than 5 pages in the same way. While the user reads
  older messages, we keep all of them.
- Marks (sent, delivered, file ended, answered, and call ended) each come after
  the event they refer to, and windows always end at the newest event. Because
  of this, pages do not need `refers`.
- `threadEffective` stores effective times for the window. A new event has heads
  as its parents, so this is enough to order it.
- For unread counts, the thread keeps the ranks and IDs of unread messages from
  before the window. When a device reads the chat up to a rank, we drop the ones
  up to that rank.
- `threadWrote` derives the latest member names from the active window.
- Files to fetch are also taken from the loaded windows. A file older than every
  window simply waits until the chat pages back to it.
- Scrolling back reads older entries from the window first, and then pages from
  SQLite via `ReadPage`. We only query the home when SQLite has no older rows.

## Account state

`applyEvent` stays order-dependent. Older pages of the account graph only arrive
while a new device is filling in its history. When that happens, the update
requests `ReadAccount`, and the reader folds the graph from the database. Once
the read returns, the update applies any events that were added since the
request was made. Until then, the account state stays as it was.

## Serving a device that catches up

When a device catches up, it sends `Summary`, then a `Want` of 64 IDs for each
chunk of missing heads, and then `History` for older pages. Each `Want` is a
single query of up to 64 rows, and the reader merges any `Want` requests queued
for the same peer. Each `History` is a single recursive query. Catching up on
5,000 events takes about 80 queries, all on the reader thread, and the responses
are sent in `Events` messages of at most 64 KB, just as they are now.

## Tests

The tests will run against the real store, i.e. `HTox.Store` on SQLite.
`Tox.Client.update` and commands will run the same way as in the app. Most tests
will use `:memory:`, like `StoreSpec` does now. Tests that need to reopen the
database will use a file in a temporary directory.

- A QuickCheck property will test rebuilding the index from the database. It
  adds events in random orders (including gaps, history pages, and duplicates),
  writes them, reopens the database, and compares the rebuilt index with the
  in-memory one.
- To test crashes, we will queue changes, drop the queue without writing, and
  reopen the database. The rebuilt index must match the last write, and a
  session with a test home must recover the missing events.
- For `Want` and `History`, a property test will check that responses from the
  database match those of the current `Session.answer` over the same events for
  random graphs, including the limit and ties in rank. We will keep the old
  store in the tests as the reference implementation.
- For catch-up, a home with 5,000 events will serve a new device while we count
  the queries using a counting wrapper around the connection.
- A paging test will check that scrolling back in a linked chat reads pages in
  display order along with their marks, and only queries the home when the
  database has no older rows.
- We will also test `History` with multiple graphs, parents in other graphs,
  ties in rank, and a limit that cuts through a tie.
- For effective times, inserting the same events children first, parents first,
  and in random orders must produce the same `effective` column and the same
  page order.
- To guard against drift, after any random sequence of updates, unread counts
  and marks must both match a recount from the database (never two marks of the
  same kind for one event), and `added` must be empty at the start of each
  update.
- To check memory usage, we will run 10,000 updates on a test executable with
  `-T` and verify that live bytes per event after a major collection (with the
  copying collector) stay under a bound.
- Migration tests will cover backfilling the new columns on an existing database
  with events, including recovery after a mid-migration crash.
- Finally, we will check that no reads happen on the UI thread. Hatter calls the
  app on bound threads, while our own threads are not bound, so `using`
  checks whether it is on a bound thread. The app logs such a read, while the
  tests make it throw and perform a read on a bound thread to check that it
  does.

The hs-toxsync tests will continue testing the pure index on its own against the
store cases in the conformance suite.

## Measuring afterwards

- On desktop, we will compare live bytes in `Load.hs` before and after the
  change, using the copying collector on the same 62,000 events.
- On the phone, we will run the same A/B test as for the nursery: both APKs on
  iphy_toxxi, 60 s on the chat list, measured with `dumpsys meminfo`. We will
  alternate for two runs each. If the phone follows the benchmark, "Unknown"
  should drop by about 65 MB.
- For the rest of the heap, we won't use `-hT` censuses, because they stop when
  the app is idle and count pinned memory differently depending on the
  collector. Instead, a debug build will get a "census now" action on the debug
  screen (`requestHeapCensus`, followed by a major collection), so we can take a
  census on demand. To see which objects hold the memory, we will run the
  terminal hTox with profiling on desktop against a copy of the profile
  database, using `-hy` (by type) and `-hr` (by retainer).
- To check for jank, we will run an A/B scroll test with gfxinfo to verify that
  SQLite paging does not reintroduce jank.
- We will also record profile load and backfill durations on the debug screen
  and in the logs. On the phone, we will measure normal start-up before and
  after, plus the first start-up after migration using the real
  keystore-encrypted database. On desktop, `Load.hs` will benchmark a
  62,000-event database built via `HTox.Store`. Start-up must not regress.
- There is no automated cross-client test yet that runs the Haskell linked
  device against toxxi as the home. Before finishing, we will run a lab toxxi
  instance (with separate data directories) as the home and terminal hTox as the
  linked device on a fresh database. We will pair both clients, write 5,000
  events from the home, verify sync, restart hTox and verify again, scroll back,
  and send a message from hTox. This script lives outside this repository
  because it names another client.

## Stages

We will ship one schema version across five stages. Each stage must have passing
tests, a phone check, and measurements before we start the next one.

1.  Add the index as `Tox.Sync.Index` in hs-toxsync alongside the existing
    store. Property tests check heads, gaps, frontier, lowest rank, and `member`
    against the store for random insertion orders, and the load benchmark
    measures it against the store. This stage makes no app changes and needs no
    phone check.
2.  Add the schema (all new columns, `sync_parents`, and the backfill), the
    reader thread, and `ReadEvents` and `ReadHistory` along with the property
    test against the old `Session.answer`. Since this is the first build that
    migrates the database, we will back up the hTox data on the phone before
    installing it. On the phone, check that sync works as before and measure
    start-up times.
3.  Move `Store.older` and profile loading off the UI thread, and add the start
    screen. This alone fixes the existing UI-thread reads. On the phone, measure
    start-up times and check scrolling back in a chat of an own profile.
4.  Page chat threads, using effective times from the database. On the phone,
    run the memory and jank A/B tests.
5.  Add reads for the account fold, marks, and `matching`, add the queries for
    the home, and replace the store with the index (keeping no raw bytes or
    decoded events). On the phone, run the memory A/B test against the numbers
    from stage 1, followed by the test against toxxi.

Stage 5 covers linked devices only. A home profile will keep its events in
memory for now, because no home we run has much history, so switching it to the
index would not free anything yet. Without the events in memory, recording would
need reads for:

- message events since we became the home
- the marks for an event
- message events from before we became the home (we search for these again after
  every start-up; storing them would avoid that search, but would require a new
  schema version)

# Alternatives Considered

## Doing nothing

If we don't do this, the heap will continue to grow by about a kilobyte per
event, so a busy account adds megabytes a day, and start-up will keep hashing
and decoding every event. On the phone, Android kills large background apps
first.

## Smaller events in memory

We could store `ShortByteString` IDs and raw bytes, and decode events on demand.
This would save about half the memory, but heap usage would still grow with
history, and chat threads would still retain every decoded event.

## The whole store in SQL

Instead of keeping an index in memory, we could run membership, head, and gap
checks as SQL queries. The disadvantage is that this would block the pure update
loop on SQLite for every incoming event, including UI taps. Keeping the index in
memory only costs about 140 bytes per event.

## Compact regions

`GHC.Compact` keeps data away from the garbage collector. However, it cannot
hold pinned `ByteString`s, and we would still be keeping every event in memory.
