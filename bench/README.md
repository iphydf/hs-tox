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

This prints a table for each number. Cells show the median of all runs and the
90th percentile in parentheses. Use `bench list` to see all situations and roads.

A pair starts with the library of the sender (e.g. `c-hs`). There are two more
pairs to compare with:

- `best`: The fastest possible transfer. Nothing gets lost and the queues are
  endless.
- `tcp`: A direct TCP connection to the friend (like a download from a website).

Use `--output` to save the results. Then you can compare two versions:

```sh
bazel run -c opt //hs-tox/bench -- compare before.tsv after.tsv
```

We compare runs with the same seed. This only prints "better" or "WORSE" if it's
unlikely to be chance.

## Simulation

- Lines have a speed, a queue, a delay, jitter, and losses. The speed can change.
  All packets of a person go through the same queue.
- Mobile lines use recordings from a moving car. Winstein, Sivaraman, and
  Balakrishnan made them for Sprout. We took them from
  [mahimahi](https://github.com/ravinet/mahimahi/tree/master/traces).
- There are NATs, 2 relays, and 20 public nodes. These nodes use c-toxcore.
- We simulate TCP for relays and for other people on the same line.

A line only depends on the seed and the time. It doesn't depend on the packets,
so all libraries lose packets at the same moments.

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

- The simulation ignores CPU time. The CPU can be slower than a fast line. The
  `video` situation shows the CPU time for each library.
- Relay connections accept all data immediately. Real sockets have a limited
  buffer.
- We only have recordings for mobile lines. All other lines are guesses with
  typical speeds and delays.
