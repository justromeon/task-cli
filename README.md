# task-cli

A minimal command-line task manager written in Haskell. Tasks are stored in `./tasks.json`.

## Requirements

- GHC 9.10 (`base ^>= 4.20.2.0`)
- Cabal 3.4+

Both can be installed via [GHCup](https://www.haskell.org/ghcup/).

## Build and Test

```sh
cabal build
cabal test
```

## Usage

```sh
# Add a task
cabal run task-cli -- add "Buy milk"

# Update task status (todo | in-progress | done)
cabal run task-cli -- mark 1 in-progress
cabal run task-cli -- mark 1 done

# List all tasks or filter by status
cabal run task-cli -- list
cabal run task-cli -- list todo
```

## Install (Optional)

To install `task-cli` as a standalone CLI command:

```sh
cabal install exe:task-cli --overwrite-policy=always
```

Make sure Cabal's binary directory is in your `PATH`:

```sh
export PATH="$HOME/.cabal/bin:$PATH"
```

Then run commands directly, e.g. `task-cli list`.

## License

BSD-3-Clause. See [LICENSE](LICENSE).
