# lsd

Haskell library and small CLI for pre-decimal British currency (£sd: pounds, shillings, pence and farthings).

The pre-decimal system uses 20 shillings per pound, 12 pence per shilling and 4 farthings per penny. A guinea is 21 shillings.

## Types

- `Pounds`, `Shillings`, `Pence`, `Farthings` — `Int` aliases for each denomination.
- `LSD` — normalized amount (`LSD Pounds Shillings Pence Farthings`).
- `CoinNote` — farthing to ten-pound coins: `Farthing`, `Halfpenny`, `Penny`, `Threepence`, `Sixpence`, `Shilling`, `Florin`, `HalfCrown`, `Crown`, `Guinea`, `TenShilling`, `OnePound`, `FivePound`, `TenPound`.

## API

| Function | Description |
| --- | --- |
| `value :: CoinNote -> Farthings` | Value of a coin in farthings. |
| `mkLSD :: Pounds -> Shillings -> Pence -> Farthings -> LSD` | Build a normalized amount (carries overflow up: 4 farthings = 1 penny, 12 pence = 1 shilling, 20 shillings = 1 pound). |
| `toFarthings :: LSD -> Farthings` | Convert an amount to farthings. |
| `toCoins :: Farthings -> [CoinNote]` | Greedy decomposition into the largest coins first. |
| `coinsLSD :: [CoinNote] -> LSD` | Sum a list of coins into a normalized amount. |
| `txt :: ToTxt a => a -> Txt` | Render an `LSD` amount (e.g. `£1 2/3½`), a coin list or an `Int` as `Data.Text.Text`. |
| `putPriceCoin :: Pounds -> Shillings -> Pence -> Farthings -> IO ()` | Print the rendered price and the coin breakdown. |

`LSD` is also a `Semigroup`: `a <> b` adds the two amounts and normalizes the result.

## Usage

```haskell
import qualified Data.Text.IO as TIO
import LSD

main :: IO ()
main = do
  let price = mkLSD 1 2 3 2
  print (toFarthings price)
  print (toCoins (toFarthings price))
  TIO.putStrLn (txt price)
```

## CLI

The executable reads four integers from one line — pounds, shillings, pence and farthings — and prints the rendered price and coin breakdown:

```bash
stack build
stack exec lsd-exe
```

Input:

```text
1 2 3 2
```

Output:

```text
Price: £1 2/3½
Coins: OnePound, Florin, Threepence, Halfpenny
```

## Building

This is a Stack project (`stack.yaml`):

```bash
stack build
```

## License

BSD-3-Clause. See `LICENSE`.
