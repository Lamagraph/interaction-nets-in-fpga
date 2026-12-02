#!/usr/bin/env bash
# =============================================================================
# Generate an IDE "synthesis wizard" IP core (Pcie_Sgdma_Top, Uart_Master_Top,
# ...) with GowinSynthesis, the same way the IDE does it.
#
# The IP directory holds the checked-in inputs:
#   <name>.prj.in  GowinSynthesis project template; its basename names the output
#                  IP directory and project. @GOWIN_IDE@ is replaced by the IDE path.
#   <name>.ipc     Only file= is read, to name the generated Verilog files.
#                  Underscore-prefixed IPCs may supply file= but are not copied.
#   Other files    Copied to the synthesis directory; .vh files are not copied to
#                  the IP directory itself.
#
# Output directory (--out defaults to the current directory):
#   <out>/<project>/                  copied inputs and generated Verilog files
#   <out>/<project>/temp/<project>/   Gowin project, logs, and synthesis artifacts
#
# Usage:
#   GOWIN_IDE=/path/to/Gowin_EDA/IDE ./gen-ip.sh <ip-dir> [--out DIR]
# =============================================================================
set -euo pipefail

usage() { sed -n '2,/^# =====/p' "${BASH_SOURCE[0]}" | sed '$d' | sed 's/^# \{0,1\}//'; }

# Parse arguments.
ip_dir=""
out=""
while [ $# -gt 0 ]; do
    case "$1" in
    --out)
        out="${2:?--out needs a directory}"
        shift 2
        ;;
    -h | --help)
        usage
        exit 0
        ;;
    -*)
        echo "error: unknown option '$1' (try --help)" >&2
        exit 2
        ;;
    *)
        [ -z "$ip_dir" ] || {
            echo "error: only one <ip-dir> allowed" >&2
            exit 2
        }
        ip_dir="$1"
        shift
        ;;
    esac
done
[ -n "$ip_dir" ] || {
    usage >&2
    exit 2
}
[ -d "$ip_dir" ] || {
    echo "error: '$ip_dir' is not a directory" >&2
    exit 1
}
ip_dir=$(cd -- "$ip_dir" && pwd -P)

# Locate the IDE and its runtime libraries.
ide="${GOWIN_IDE:-}"
if [ -z "$ide" ] || [ ! -x "$ide/bin/GowinSynthesis" ]; then
    echo "error: set GOWIN_IDE to the IDE directory that contains bin/GowinSynthesis" >&2
    exit 1
fi

export DYLD_FRAMEWORK_PATH="$ide/lib${DYLD_FRAMEWORK_PATH:+:$DYLD_FRAMEWORK_PATH}"
export DYLD_LIBRARY_PATH="$ide/lib:$ide/plugins/ide${DYLD_LIBRARY_PATH:+:$DYLD_LIBRARY_PATH}"
export LD_LIBRARY_PATH="$ide/lib:$ide/plugins/ide${LD_LIBRARY_PATH:+:$LD_LIBRARY_PATH}"

# Read the IP inputs and derive the project and file names.
shopt -s nullglob
templates=("$ip_dir"/*.prj.in)
ipcs=("$ip_dir"/*.ipc)
shopt -u nullglob
[ "${#templates[@]}" -eq 1 ] || {
    echo "error: need exactly one *.prj.in in $ip_dir" >&2
    exit 1
}
[ "${#ipcs[@]}" -ge 1 ] || {
    echo "error: no *.ipc in $ip_dir" >&2
    exit 1
}
template="${templates[0]}"
project_name="${template##*/}"
project_name="${project_name%.prj.in}"

file_name=""
for ipc in "${ipcs[@]}"; do
    file_name=$(sed -n 's/^file=//p' "$ipc" | head -n 1 | tr -d '\r')
    if [ -n "$file_name" ]; then
        break
    fi
done
[ -n "$file_name" ] || {
    echo "error: no file= in any *.ipc in $ip_dir" >&2
    exit 1
}

prj_opt() {
    sed -n "s/.*type=\"$1\" value=\"\\([^\"]*\\)\".*/\\1/p" "$template" | head -n 1
}
vg=$(prj_opt output_file)
vg_tmpl=$(prj_opt output_template)
[ -n "$vg" ] || {
    echo "error: no output_file option in $template" >&2
    exit 1
}

# Prepare the output directory.
out_root="${out:-$PWD}"
mkdir -p "$out_root"
out_root=$(cd -- "$out_root" && pwd -P)
ip_out="$out_root/$file_name"
mkdir -p "$ip_out"

find "$ip_out" -maxdepth 1 -type f \( -name '*.vh' -o -name '_*' \) -exec rm -f {} \;
find "$ip_dir" -maxdepth 1 -type f ! -name '*.prj.in' ! -name '*.vh' ! -name '_*' \
    -exec cp -f {} "$ip_out/" \;

echo "IDE:    $ide"
echo "IP:     $project_name ($file_name)"

tmp="$ip_out/temp/$project_name"
mkdir -p "$tmp"
log="$tmp/$file_name.log"

find "$ip_dir" -maxdepth 1 -type f ! -name '*.prj.in' ! -name '*.ipc' ! -name '_*' \
    -exec cp -f {} "$tmp/" \;

# Render the GowinSynthesis project with the real IDE path.
escaped_ide=$(printf '%s' "$ide" | sed 's/[&\\#]/\\&/g')
prj="$tmp/$project_name.prj"
sed "s#@GOWIN_IDE@#${escaped_ide}#g" "$template" >"$prj"

# Drop stale outputs so a failed run cannot look successful.
rm -f -- "$tmp/$vg" "$log" "$tmp/synthesis.log"
if [ -n "$vg_tmpl" ]; then
    rm -f -- "$tmp/$vg_tmpl"
fi

# Synthesize, retrying on transient license failures.
attempt=1
max_attempts=3
while :; do
    rm -f -- "$log"
    synthesis_output=$(
        cd -- "$tmp" && "$ide/bin/GowinSynthesis" -prj "$prj" 2>&1
    ) || true

    if [ -s "$tmp/$vg" ] && grep -q 'module' "$tmp/$vg"; then
        break
    fi

    license_output="$synthesis_output"
    if [ -s "$log" ]; then
        license_output="$license_output
$(cat "$log")"
    fi
    if [ "$attempt" -lt "$max_attempts" ] &&
        printf '%s\n' "$license_output" | grep -qi 'license verification failed'; then
        echo "license check failed (attempt $attempt/$max_attempts), retrying..." >&2
        attempt=$((attempt + 1))
        sleep 1
        continue
    fi

    echo "error: GowinSynthesis did not produce a valid netlist $vg." >&2
    echo "----- last lines of the log -----" >&2
    if [ -s "$log" ]; then
        tail -n 30 "$log" >&2
    elif [ -n "$synthesis_output" ]; then
        printf '%s\n' "$synthesis_output" | tail -n 30 >&2
    else
        echo "no Gowin log or command output was produced" >&2
    fi
    exit 1
done

# Install the netlist beside the copied IP inputs.
out_netlist="$ip_out/$file_name.v"
cp -f "$tmp/$vg" "$out_netlist"
echo "wrote $out_netlist"

if [ -n "$vg_tmpl" ] && [ -f "$tmp/$vg_tmpl" ]; then
    out_tmpl="$ip_out/${vg_tmpl##*/}"
    cp -f "$tmp/$vg_tmpl" "$out_tmpl"
    echo "wrote $out_tmpl"
fi
