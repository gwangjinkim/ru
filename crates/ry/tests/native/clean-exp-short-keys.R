# `Num.exp` over its whole range against base's `exp` of a vector, and a dict whose short text keys
# go from few to many, with one removed and one long.
exponentials <- function(x: List<F64>) -> List<F64> List.map(x, function(v) Num.exp(v))
x <- c(-800, -745.2, -708.5, -512, -511.9999, -37.3, -1, -1e-3, -2^-24, -2^-25, -2^-26, 0, 1e-300,
  2^-25, 0.1, 1, 10, 300.123, 511.999, 512, 709.7, 709.8, Inf, -Inf, seq(-520, 520, length.out = 4001))
cat(identical(List.to_r(exponentials(List.from_r(x))), exp(x)), "\n")

counted <- function(keys: List<Str>, dropped: Str) -> Str {
  counts <- Dict.empty()
  for (key in keys) {
    counts <- Dict.update(counts, key, function(found: Result<I64, :Missing>) -> Result<I64, :Missing> :Ok(Result.with_default(found, 0) + 1))
  }
  counts <- Dict.remove(counts, dropped)
  text: Str <- ""
  for (key in keys) {
    text <- f"{text}{key}={Num.to_str(Result.with_default(Dict.get(counts, key), -1))} "
  }
  text
}
few <- ["a", "b", "", "a", "a key too long to lie in two words", "b"]
many <- List.concat(few, ["c", "d", "e", "f", "g", "h", "i", "c", "j"])
cat(counted(few, "zz"), counted(few, "b"), counted(many, "c"), sep = "\n")
