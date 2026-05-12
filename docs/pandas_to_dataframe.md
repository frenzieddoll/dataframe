# pandas → dataframe チートシート

pandas で書いていた処理を、この Haskell `dataframe` ライブラリでどう書くかの対応表です。
左に pandas、右に dataframe を並べています。

前提のセットアップ:

```haskell
import qualified DataFrame as D
import qualified DataFrame.Functions as F
import DataFrame.Operators
```

```python
import pandas as pd
import numpy as np
```

---

## 1. CSV / IO

### 1.1 基本の読み書き

| pandas | dataframe |
|---|---|
| `pd.read_csv("a.csv")` | `D.readCsv "a.csv"` |
| `pd.read_csv("a.tsv", sep="\t")` | `D.readTsv "a.tsv"` |
| `df.to_csv("o.csv", index=False)` | `D.writeCsv "o.csv" df` |

### 1.2 ヘッダー / 行スキップ / コメント行 (Phase 1)

```python
pd.read_csv("a.csv", skiprows=2, skipfooter=1, comment="#",
            nrows=1000, usecols=["a", "c"])
```

```haskell
D.readCsvWithOpts
    D.defaultReadOptions
        { D.skipRows = 2
        , D.skipFooter = 1
        , D.commentPrefix = Just '#'
        , D.rowLimit = Just 1000
        , D.useCols = Just ["a", "c"]
        }
    "a.csv"
```

### 1.3 ヘッダーがない / 自分で名前をつける

```python
pd.read_csv("a.csv", header=None)
pd.read_csv("a.csv", names=["x", "y", "z"])
```

```haskell
D.readCsvWithOpts D.defaultReadOptions { D.headerSpec = D.NoHeader }       "a.csv"
D.readCsvWithOpts D.defaultReadOptions { D.headerSpec = D.ProvideNames ["x","y","z"] } "a.csv"
```

### 1.4 圧縮 / エンコーディング (Phase 1)

```python
pd.read_csv("a.csv.gz")             # auto-detect
pd.read_csv("a.csv", encoding="shift_jis")
```

```haskell
-- gzip は拡張子 / マジックバイトで自動判別 (default: AutoCompression)
D.readCsv "a.csv.gz"

-- 任意の TextEncoding を渡す
import qualified Data.ByteString as BS
import qualified Data.Text as T
let sjis bs = T.pack (map (toEnum . fromEnum) (BS.unpack bs))  -- 例: latin1 用ダミー
D.readCsvWithOpts
    D.defaultReadOptions { D.textEncoding = D.CustomEncoding "shift_jis" sjis }
    "a.csv"
```

---

## 2. 行・列の選択

### 2.1 列を選ぶ / 落とす

| pandas | dataframe |
|---|---|
| `df[["a", "b"]]` | `D.select ["a", "b"] df` |
| `df.drop(columns=["a"])` | `D.exclude ["a"] df` |
| `df.rename(columns={"a": "x"})` | `D.rename "a" "x" df` |

### 2.2 行のフィルタリング

```python
df[df["x"] > 3]
df[(df["x"] > 3) & (df["y"] == "a")]
```

```haskell
D.filterWhere (F.col @Int "x" .>. 3) df

D.filterWhere
    (F.col @Int "x" .>. 3 .&&. F.col @T.Text "y" .==. "a")
    df
```

### 2.3 head / tail / nth

| pandas | dataframe |
|---|---|
| `df.head(5)` | `D.take 5 df` |
| `df.tail(5)` | `D.takeLast 5 df` |

---

## 3. 列の派生 / 変換

```python
df["price_with_tax"] = df["price"] * 1.1
df.assign(log_price=np.log(df["price"]))
```

```haskell
D.derive "price_with_tax" (F.col @Double "price" * 1.1) df

D.derive "log_price" (log (F.col @Double "price")) df
```

---

## 4. 文字列演算 (Phase 2)

```python
df["name"].str.contains("foo")
df["name"].str.startswith("Mr")
df["name"].str.lower()
df["name"].str.strip()
df["name"].str.len()
df["name"].str.replace("foo", "bar")
df["name"].str.contains("^[A-Z]", regex=True)
```

```haskell
F.contains "foo"       (F.col @T.Text "name")    -- :: Expr Bool
F.startsWith "Mr"      (F.col @T.Text "name")
F.textLower            (F.col @T.Text "name")    -- :: Expr Text
F.textStrip            (F.col @T.Text "name")
F.textLength           (F.col @T.Text "name")    -- :: Expr Int
F.textReplace "foo" "bar" (F.col @T.Text "name")
F.regexMatch "^[A-Z]"  (F.col @T.Text "name")    -- :: Expr Bool
```

`derive` / `filterWhere` に渡して使います。

```haskell
df
  & D.derive "name_low" (F.textLower (F.col @T.Text "name"))
  & D.filterWhere (F.contains "manager" (F.col @T.Text "name_low"))
```

---

## 5. 欠損値 (Phase 2)

```python
df["x"].fillna(method="ffill")
df["x"].fillna(method="bfill")
df["x"].interpolate()
df.dropna()
df.dropna(thresh=2)
df.dropna(subset=["a", "b"])
df.fillna(0)
```

```haskell
D.fillForward "x" df
D.fillBackward "x" df
D.interpolateLinear "x" df

D.dropna D.DropAny       []        df
D.dropna (D.DropThresh 2) []       df
D.dropna D.DropAny       ["a","b"] df

D.impute (F.col @(Maybe Double) "x") 0 df
```

---

## 6. 累積 / ランキング (Phase 2)

```python
df["x"].cumsum()
df["x"].cumprod()
df["x"].cummax()
df["x"].rank(method="dense")
df["x"].rank(method="average")
```

```haskell
D.cumsum  "x" "x_cum"  df
D.cumprod "x" "x_cum"  df
D.cummax  "x" "x_cum"  df
D.rank D.MethodDense   "x" "x_r" df
D.rank D.MethodAverage "x" "x_r" df
```

---

## 7. 重複処理 (Phase 2)

```python
df.duplicated(subset=["k"])
df.drop_duplicates(subset=["k"], keep="first")
df.drop_duplicates(subset=["k"], keep="last")
df.drop_duplicates(subset=["k"], keep=False)
```

```haskell
D.duplicated "is_dup" D.KeepFirst ["k"] df  -- 結果は Int 0/1 列
D.dropDuplicates D.KeepFirst ["k"] df
D.dropDuplicates D.KeepLast  ["k"] df
D.dropDuplicates D.KeepNone  ["k"] df
```

---

## 8. ソート

| pandas | dataframe |
|---|---|
| `df.sort_values("x")` | `D.sortBy [D.Asc (F.col @Int "x")] df` |
| `df.sort_values("x", ascending=False)` | `D.sortBy [D.Desc (F.col @Int "x")] df` |
| `df.sort_values(["k", "x"])` | `D.sortBy [D.Asc (F.col @T.Text "k"), D.Asc (F.col @Int "x")] df` |

---

## 9. グループ集約

### 9.1 1 つの集約

```python
df.groupby("country")["amount"].mean()
```

```haskell
df
  & D.groupBy ["country"]
  & D.aggregate ["avg_amount" .= F.mean (F.col @Double "amount")]
```

### 9.2 複数の集約

```python
df.groupby("country").agg(
    avg_amount=("amount", "mean"),
    n=("amount", "count"),
    max_amount=("amount", "max"),
)
```

```haskell
df
  & D.groupBy ["country"]
  & D.aggregate
        [ "avg_amount" .= F.mean    (F.col @Double "amount")
        , "n"          .= F.count   (F.col @Double "amount")
        , "max_amount" .= F.maximum (F.col @Double "amount")
        ]
```

### 9.3 group transform (集計を元の行数にブロードキャスト) (Phase 4)

```python
df["amount_per_country_mean"] = df.groupby("country")["amount"].transform("mean")
df["dev"] = df["amount"] - df.groupby("country")["amount"].transform("mean")
```

```haskell
df
  & D.transformBy ["country"]
        ["amount_per_country_mean" .= F.mean (F.col @Double "amount")]
  & D.derive "dev"
        ( F.col @Double "amount"
            - F.over ["country"] (F.mean (F.col @Double "amount"))
        )
```

(`F.over` を直接 `derive` に渡しても同じ意味。`transformBy` は複数同時に行いたい時の sugar。)

### 9.4 group filter (グループ単位で行を絞る) (Phase 4)

```python
df.groupby("country").filter(lambda g: g["amount"].sum() > 1000)
```

```haskell
D.groupFilter ["country"]
    (F.sum (F.col @Double "amount") .>. F.lit (1000.0 :: Double))
    df
```

### 9.5 グループ内の head / tail / nth / 連番 (Phase 4)

```python
df.groupby("country").head(2)
df.groupby("country").tail(1)
df.groupby("country").nth(0)
df["row_in_group"] = df.groupby("country").cumcount()
```

```haskell
D.groupHead 2 ["country"] df
D.groupTail 1 ["country"] df
D.groupNth  0 ["country"] df
D.cumcount "row_in_group" ["country"] df
```

---

## 10. 時系列ラグ / Rolling (Phase 5)

```python
df["x"].shift(1)
df["x"].shift(-1)
df["x"].diff()
df["x"].pct_change()

df["x"].rolling(3).sum()
df["x"].rolling(3).mean()
df["x"].rolling(3).min()
df["x"].rolling(3).max()
```

```haskell
D.shift   1   "x" "x_lag"  df
D.shift (-1) "x" "x_lead" df
D.diff       "x" "x_d"    df
D.pctChange  "x" "x_pct"  df

D.rollingSum  3 "x" "rs" df
D.rollingMean 3 "x" "rm" df
D.rollingMin  3 "x" "rmin" df
D.rollingMax  3 "x" "rmax" df
```

> 注: 現状はソース列が非 null の `Int` / `Double` のみ対応。Maybe 列は先に `fillForward` / `impute` してください。`resample` / `mergeAsof` は今後の課題。

---

## 11. Reshape (Phase 3)

### 11.1 melt (wide → long)

```python
pd.melt(df, id_vars=["id"], value_vars=["x", "y"])
```

```haskell
D.melt ["id"] ["x", "y"] df
-- value_vars を省略すると id 以外の全列が対象
D.melt ["id"] [] df
```

### 11.2 pivot (long → wide, sum 集約のみ)

```python
df.pivot_table(index="region", columns="product", values="sales", aggfunc="sum", fill_value=0)
```

```haskell
D.pivotSum ["region"] "product" "sales" df
```

> 任意の集約関数を取る一般 `pivot_table` は今後の課題(現状は sum / Double 限定)。

### 11.3 explode (リスト列 → 行)

```python
df.explode("tags")
```

```haskell
D.explode @T.Text "tags" df   -- 要素型を TypeApplications で指定
D.explode @Int    "scores" df
```

### 11.4 one-hot encoding

```python
pd.get_dummies(df, columns=["color"])
```

```haskell
D.getDummies "color" df
-- ↑ 元の color 列が落ち、color_red / color_blue / ... という Bool 列が増える
```

---

## 12. Join

```python
pd.merge(a, b, on="k", how="inner")
pd.merge(a, b, on="k", how="left")
pd.merge(a, b, on="k", how="right")
pd.merge(a, b, on="k", how="outer")
```

```haskell
D.innerJoin     ["k"] a b
D.leftJoin      ["k"] a b
D.rightJoin     ["k"] a b
D.fullOuterJoin ["k"] a b
```

---

## 13. 統計

```python
df["x"].mean()
df["x"].median()
df["x"].std()
df["x"].quantile(0.9)
df.describe()
df[["x", "y"]].corr()
```

```haskell
D.mean              "x" df
D.median            "x" df
D.standardDeviation "x" df
D.percentile 90     "x" df          -- 0..100 で渡す
D.summarize df
D.correlation "x" "y" df            -- ペアワイズ (Just Double)
```

---

## 14. 全体パイプラインの例

pandas:

```python
sales = (
    pd.read_csv("sales.csv.gz", skiprows=1, usecols=["date","region","product","amount"])
      .assign(amount=lambda d: d["amount"].fillna(0))
      .query("amount > 0")
      .assign(month=lambda d: pd.to_datetime(d["date"]).dt.to_period("M"))
      .groupby(["region", "product"], as_index=False)
      .agg(total=("amount", "sum"), n=("amount", "count"))
      .sort_values(["region", "total"], ascending=[True, False])
)
```

dataframe(`F.over` / `transformBy` などを活用):

```haskell
import Data.Function ((&))

sales <- D.readCsvWithOpts
    D.defaultReadOptions
        { D.skipRows = 1
        , D.useCols  = Just ["date","region","product","amount"]
        }
    "sales.csv.gz"

let result =
        sales
          & D.impute (F.col @(Maybe Double) "amount") 0
          & D.filterWhere (F.col @Double "amount" .>. 0)
          & D.derive "month" (F.parseDate "%Y-%m-%d" (F.col @T.Text "date"))
          & D.groupBy ["region", "product"]
          & D.aggregate
                [ "total" .= F.sum   (F.col @Double "amount")
                , "n"     .= F.count (F.col @Double "amount")
                ]
          & D.sortBy
                [ D.Asc  (F.col @T.Text "region")
                , D.Desc (F.col @Double "total")
                ]
```

---

## 命名規則の差(まとめ)

| 概念 | pandas | dataframe |
|---|---|---|
| 列参照 | `df["x"]` | `F.col @Int "x"` (型を明示) |
| リテラル | 暗黙 | `F.lit (3 :: Int)` |
| 比較 | `==`, `>`, `<` | `.==.`, `.>.`, `.<.` |
| 論理積 / 和 / 否定 | `&`, `|`, `~` | `.&&.`, `.||.`, `F.not` |
| 集約 (groupby後) | `.agg({"x":"sum"})` | `D.aggregate [".." .= F.sum ..]` |
| 集約をブロードキャスト | `transform` | `F.over keys ..` / `D.transformBy` |
| 新列を作る | `df.assign(c=...)` | `D.derive "c" expr df` |
| インプレース更新 | `df["x"] = ...` | 純粋関数なので `let df' = ...` |

---

## 未対応 / 今後の課題

- `resample` (時刻列に基づく集約) / `merge_asof`
- 任意集約関数を取る一般 `pivot_table` (現状 sum/Double のみ)
- Categorical dtype と `cut` / `qcut`
- `rolling` の指数加重 (`ewm`) と group 内 rolling
- IO: Excel / SQL / HTML / clipboard
- 文字列クエリ DSL (`df.query("x > 3")`)

詳しくは `README.md` の「Phase 別の改修履歴」と各モジュールの haddock を参照してください。
