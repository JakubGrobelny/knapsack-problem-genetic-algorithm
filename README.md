# knapsack-ga

Simple genetic algorithm solving the 0/1 knapsack problem.

## Prerequisites

- [Stack](https://docs.haskellstack.org/en/stable/install_and_upgrade/)

## Build

```sh
stack build
```

## Run

```sh
stack run -- problems/camping.json
```

Options:

- `-s`, `--seed N` – seed of the random number generator
- `-v`, `--verbose` – print statistics of every generation
- `-h`, `--help` – show help
