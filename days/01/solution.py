import polars as pl

# Part 1
def more_common(df: pl.DataFrame, n: int, col: str = "id"):
  return(
    df.group_by(col)
    .len()
    .top_k(n, by="len")
  )

# Part 2
def less_common(df: pl.DataFrame, n: int, col: str = "id"):
  return(
    df.group_by(col)
    .len()
    .bottom_k(n, by="len")
  )

# Load data
df = pl.read_csv("data/day_01.txt", new_columns=["id"])

# Solution 1
more_common(df, 3)["id"].product()

# Solution 2
less_common(df, 3)["id"].product()
