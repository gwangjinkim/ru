#!/usr/bin/env bash
# Reruns Ru's published speed comparison: GNU R, ry and Ru on the same programs on this machine, in
# shuffled rounds. It downloads the official release archives of ry and Ru, keeps everything in a
# scratch directory, and installs nothing.
#
#   tools/bench/rerun.sh                 the post's script, then 3 rounds of the three suites
#   tools/bench/rerun.sh --rounds 10     more rounds, for narrower intervals
#   tools/bench/rerun.sh public          one suite: public, kernels or applications
#
# The three suites take about 30 minutes; `rerun.sh public --rounds 1` takes about 5.
#
# It needs GNU R (4.6.2 for the published comparison), Python 3.11 or newer, and curl, on Linux
# x86_64 or macOS on Apple silicon. RU_ARCHIVE and RY_ARCHIVE name archives to use instead of
# downloading them.
set -euo pipefail

ru_tag=ru-0.1.0
ry_tag=0.5.1
root=$(cd "$(dirname "$0")/../.." && pwd)

case "$(uname -s) $(uname -m)" in
"Linux x86_64")
	target=x86_64-unknown-linux-gnu
	ry_sha256=dd8e5d191eeeff1c2c5f25a9f8d8b6573e9cbb1acf274c864c4a8350cbe076e4
	;;
"Darwin arm64")
	target=aarch64-apple-darwin
	ry_sha256=ad04655242055920f4618c89f23a2b638f526a636feeafb5281ed64545729427
	;;
*)
	echo "error: there is no Ru release for $(uname -s) on $(uname -m), only for Linux x86_64 and macOS arm64" >&2
	exit 1
	;;
esac

rounds=3
suites=()
while [ $# -gt 0 ]; do
	case "$1" in
	--rounds)
		rounds=${2:?--rounds needs a number}
		shift 2
		;;
	public | kernels | applications)
		suites+=("$1")
		shift
		;;
	*)
		echo "error: unknown argument '$1'; the suites are public, kernels and applications" >&2
		exit 2
		;;
	esac
done
all=
[ ${#suites[@]} -gt 0 ] || { suites=(public kernels applications) all=1; }

command -v Rscript >/dev/null || { echo "error: no Rscript on PATH; install GNU R 4.6.2 first" >&2; exit 1; }
python3 -c 'import sys; sys.exit(sys.version_info < (3, 11))' 2>/dev/null ||
	{ echo "error: python3 must be Python 3.11 or newer" >&2; exit 1; }
r_version=$(Rscript --vanilla -e 'cat(as.character(getRversion()))')
[ "$r_version" = 4.6.2 ] ||
	echo "note: this is GNU R $r_version. Ru follows 4.6.2, so results and times can differ from the published ones." >&2

scratch=$(mktemp -d "${TMPDIR:-/tmp}/ru-rerun.XXXXXX")
trap 'rm -rf "$scratch"' EXIT

sha256() { if command -v sha256sum >/dev/null; then sha256sum "$1"; else shasum -a 256 "$1"; fi | cut -d' ' -f1; }
check() { # ARCHIVE EXPECTED
	local actual
	actual=$(sha256 "$1")
	[ "$actual" = "$2" ] || { echo "error: $1 has SHA-256 $actual, expected $2" >&2; exit 1; }
}

ry_archive=${RY_ARCHIVE:-$scratch/ry-$target.tar.gz}
[ -n "${RY_ARCHIVE:-}" ] ||
	curl -fL --retry 3 -o "$ry_archive" "https://github.com/felix-andreas/ry/releases/download/$ry_tag/ry-$target.tar.gz"
check "$ry_archive" "$ry_sha256"

ru_archive=${RU_ARCHIVE:-$scratch/ru-$target.tar.gz}
if [ -z "${RU_ARCHIVE:-}" ]; then
	release=https://github.com/gwangjinkim/ru/releases/download/$ru_tag
	curl -fL --retry 3 -o "$ru_archive" "$release/ru-$target.tar.gz"
	curl -fsSL --retry 3 -o "$scratch/SHA256SUMS" "$release/SHA256SUMS"
	check "$ru_archive" "$(awk -v name="ru-$target.tar.gz" '$2 == name { print $1 }' "$scratch/SHA256SUMS")"
fi

# Each engine finds only its own files: these variables would point one at the other's.
unset RY_LIBR RY_BASE_R R_HOME R_LIBS
export XDG_CACHE_HOME=$scratch/cache LC_ALL=C.UTF-8
mkdir "$scratch/ry" "$scratch/ru"
tar -xzf "$ry_archive" -C "$scratch/ry"
tar -xzf "$ru_archive" -C "$scratch/ru"

if [ -n "$all" ]; then
	printf '\n## The script of the post: 300 small tables bound into one, then a regression\n\n'
	script=$root/tools/bench/post/orders.R
	# The first start unpacks the runtime, which no later start does.
	echo 'invisible(1)' >"$scratch/start.R"
	"$scratch/ry/ry" run --runtime ry "$scratch/start.R"
	"$scratch/ru/ry" run --runtime ry "$scratch/start.R"
	python3 -I - "$script" "$scratch" <<'PYTHON'
import statistics, subprocess, sys, time
script, scratch = sys.argv[1:]
engines = {"GNU R": ["Rscript", "--vanilla", script],
           "ry": [f"{scratch}/ry/ry", "run", "--runtime", "ry", script],
           "Ru": [f"{scratch}/ru/ry", "run", "--runtime", "ry", script]}
times, outputs = {name: [] for name in engines}, {}
for _ in range(5):
    for name, command in engines.items():
        start = time.perf_counter()
        run = subprocess.run(command, capture_output=True, text=True)
        times[name].append(time.perf_counter() - start)
        if run.returncode:
            sys.exit(f"error: {name} failed on {script}:\n{run.stderr}")
        outputs[name] = run.stdout
for name in engines:
    same = "" if name == "GNU R" else ", output identical to GNU R's" if outputs[name] == outputs["GNU R"] \
        else ", output differs from this GNU R's (its math library may round differently)"
    print(f"{name}: {statistics.median(times[name]):.2f} s{same}")
PYTHON
	printf '\n'
fi

echo "Timing ${suites[*]}, $rounds rounds. Close other programs: they distort the times."
status=0
python3 -I "$root/tools/bench/bench.py" "${suites[@]}" --release "$ru_archive" --baseline "$scratch/ry/ry" \
	--names Ru,ry --rscript "$(command -v Rscript)" --rounds "$rounds" --extra-rounds 0 --partial || status=$?
if [ "$status" -ne 0 ]; then
	echo "A program that is marked FAILED is left out of the averages. String handling needs the R package stringr;" >&2
	echo "\`just bench-packages install\` installs every package the applications suite uses." >&2
fi
exit "$status"
