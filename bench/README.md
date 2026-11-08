# Benchmarks

We measure how long people have to wait when they use Tox. For example, they
send a photo, write a message during a file transfer, or open the app. We
compare c-toxcore, hs-toxcore, and lean-toxcore, and also pairs of them.

All libraries run on a simulated network with the same lines. We don't have to
wait for real time.

## Usage

```sh
bazel run -c opt //hs-tox/bench -- run --situations photo,call --roads home,dsl
```

This prints a table for each number. Cells show the median and, in parentheses,
the worse end of the distribution (90th percentile for times, 10th for rates
where more is better). We use the nearest rank, so five runs show the middle
one and the worst one. Use `bench list` to see all situations and roads.

A pair starts with the library of the sender (e.g. `c-hs`). There are two more
pairs to compare with:

- `best`: A reference transfer without losses or queue limits. It sends 1,371
  bytes of file data per full packet without waiting for acknowledgements. This
  isn't a lower bound: TCP uses different packet sizes, and the line speed can
  change between the reference and the actual transfer.
- `tcp`: A direct TCP connection to the friend (like a download from a website).

Use `--output` to save the results. Then you can compare two versions:

```sh
bazel run -c opt //hs-tox/bench -- compare before.tsv after.tsv
```

We compare runs with the same situation, road, pair and seed. We skip numbers
missing from older files. "Better" and "WORSE" require at least three pairs of
runs and a bootstrap interval outside a 2% margin. Use more seeds before drawing
conclusions, especially about rare delays.

## Transfer time and CPU

```sh
bazel run -c opt //hs-tox/bench -- run \
  --situations video,video-read,video-batch --roads home,weak-wifi,from-phone \
  --pairs c-c,hs-hs,lean-lean --seeds 5 --jobs 1
```

All three send the same file for a given road and seed (up to 40 MB). The time
is a ratio to `best`: 1.2 means the transfer took 20% longer. Only the receiver's
UDP reads during the transfer differ:

- `video` delivers each datagram as it arrives, as before.
- `video-read` reads every millisecond and delivers the waiting datagrams one
  at a time.
- `video-batch` reads at the same times but delivers up to 16 datagrams per
  call, in arrival order. It drains the whole queue, including a short last batch.

Compare **read with batch** to isolate batching, and **video with read** to see
what the extra delay costs. One millisecond is a test condition, not a delay in
hTox. Its worker takes up to 16 datagrams that are already available. We count
calls to the simulated backend and the mean number of UDP datagrams per call,
including background traffic. Neither number is better just because it's larger.
C still processes its queued datagrams on its own iteration schedule.

CPU time includes the endpoint's adapter and client callbacks. We divide by the
completed file size (1 MB = 1,000,000 bytes), and add both endpoints **before**
taking the median. An unfinished transfer has no CPU rate. The first six fields
of each saved row are situation, road, pair, seed, CPU seconds and peak resident
memory in MiB. These last two cover the **whole worker**, including setup, the
network and public nodes. They aren't CPU or memory costs of one library.

## A phone in a pocket

`pocket` on `from-phone` starts 14 friends, stops ten after a minute and waits
five minutes before measuring the next ten. We check which friends the phone
sees online at both ends of that window. Data includes IP and transport headers
in both directions. Timer firings count calls to the library's timer, not OS
wake-ups. The radio model counts time within ten seconds of any packet, counting
overlap only once and only inside the window. This isn't a battery measurement.

## Simulation

- Lines have a speed, a queue, a delay, jitter, and losses. The speed can change.
  All packets of a person go through the same queue.
- Mobile lines use recordings from a moving car. Winstein, Sivaraman, and
  Balakrishnan made them for Sprout. We took them from
  [mahimahi](https://github.com/ravinet/mahimahi/tree/master/traces).
- There are NATs, 2 relays, and 20 public nodes. These nodes use c-toxcore.
- We simulate TCP for relays and for other people on the same line.

The same seed gives each library the same line conditions. The libraries can
send at different times, fill queues differently and lose different packets.

We use the same small client for all libraries. It also checks that no part of a
file is missing.

## Accuracy

`bench-live` sends a file over real sockets and a slow line from the Linux
kernel. You can compare the time with the simulation:

```sh
bazel run -c opt //hs-tox/bench:bench-live -- c hs 10 10 40 100000 1
```

These are the seconds until the friend has the file, with real sockets and in the
simulation:

| Line                          | File   | c    | simulated | hs  | simulated |
| :---------------------------- | -----: | ---: | --------: | --: | --------: |
| 2.5 Mbit/s, 40 ms             | 2.5 MB | 17.1 |      17.2 | 8.6 |       8.8 |
| 10 Mbit/s, 40 ms              | 10 MB  | 12.1 |      12.3 | 8.9 |       8.7 |
| 10 Mbit/s, 20 ms, 1% loss     | 10 MB  | 11.8 |      12.0 | 9.1 |       8.9 |
| 20 Mbit/s, 100 ms, 0.1% loss  | 15 MB  | 12.2 |      13.5 | 7.1 |       7.3 |
| 50 Mbit/s, 20 ms              | 40 MB  | 12.1 |      13.7 | 6.8 |       7.9 |

Our TCP is as fast as the Linux kernel without losses. It's 9% slower if the
queue only fits 10 packets, and 7 to 30% slower with losses.

## Limitations

- CPU work doesn't advance simulated time. A real CPU may not keep up with a
  fast line, even when the simulated transfer finishes on time.
- Relay connections accept all data immediately. Real sockets have a limited
  buffer.
- We only have recordings for mobile lines. All other lines are guesses with
  typical speeds and delays.
