#!/usr/bin/env bash
# =============================================================================
# Generate the SerDes IP and its PCIe support IPs under OUT/serdes.
#
# Usage:
#   GOWIN_IDE=/path/to/Gowin_EDA/IDE ./gen-serdes.sh --out DIR
# =============================================================================
set -euo pipefail

usage() { sed -n '2,/^# =====/p' "${BASH_SOURCE[0]}" | sed '$d' | sed 's/^# \{0,1\}//'; }

# Parse arguments.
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
        echo "error: unexpected argument '$1' (try --help)" >&2
        exit 2
        ;;
    esac
done
[ -n "$out" ] || {
    usage >&2
    exit 2
}

# Locate the IDE and its runtime libraries.
script_dir=$(cd -- "$(dirname -- "${BASH_SOURCE[0]}")" && pwd -P)
serdes_dir="$script_dir/Pcie/Gowin_serdes"
ide="${GOWIN_IDE:-}"
if [ -z "$ide" ] || [ ! -x "$ide/bin/GowinModgen" ] ||
    [ ! -x "$ide/bin/GowinSynthesis" ]; then
    echo "error: set GOWIN_IDE to the IDE directory containing bin/GowinModgen and bin/GowinSynthesis" >&2
    exit 1
fi

export DYLD_FRAMEWORK_PATH="$ide/lib${DYLD_FRAMEWORK_PATH:+:$DYLD_FRAMEWORK_PATH}"
export DYLD_LIBRARY_PATH="$ide/lib:$ide/plugins/ide${DYLD_LIBRARY_PATH:+:$DYLD_LIBRARY_PATH}"
export LD_LIBRARY_PATH="$ide/lib:$ide/plugins/ide${LD_LIBRARY_PATH:+:$LD_LIBRARY_PATH}"

# Check the SerDes inputs.
[ -f "$serdes_dir/serdes.mod.in" ] || {
    echo "error: missing $serdes_dir/serdes.mod.in" >&2
    exit 1
}
[ -f "$serdes_dir/serdes.csr" ] || {
    echo "error: missing $serdes_dir/serdes.csr" >&2
    exit 1
}

# Prepare the output directory and generate the PCIe support IPs.
mkdir -p "$out"
out=$(cd -- "$out" && pwd -P)

ip_out="$out/serdes"
mkdir -p "$ip_out"

echo "IDE:    $ide"
echo "SerDes: $ip_out"
"$script_dir/gen-ip.sh" "$script_dir/Pcie/Gowin_pcie_controller" --out "$ip_out"
"$script_dir/gen-ip.sh" "$script_dir/Pcie/Gowin_upar_arbiter" --out "$ip_out"
cp -f "$serdes_dir/serdes.csr" "$ip_out/serdes.csr"
echo "wrote $ip_out/serdes.csr"
cp -f "$serdes_dir/serdes.ipc" "$ip_out/serdes.ipc"
echo "wrote $ip_out/serdes.ipc"

escaped_ip_out=$(printf '%s/' "$ip_out" | sed 's/[\\&#]/\\&/g')
sed "s#@PROJECT_PATH@#${escaped_ip_out}#g" "$serdes_dir/serdes.mod.in" >"$ip_out/serdes.mod"
rm -f -- "$ip_out/serdes.v" "$ip_out/serdes_tmp.v"

# Generate the SerDes core, retrying on transient license failures.
attempt=1
max_attempts=3
while :; do
    rm -f -- "$ip_out/serdes.v" "$ip_out/serdes_tmp.v"
    if modgen_output=$(cd -- "$ip_out" && "$ide/bin/GowinModgen" -do serdes.mod 2>&1); then
        modgen_status=0
    else
        modgen_status=$?
    fi

    if printf '%s\n' "$modgen_output" | grep -qi 'license verification failed'; then
        if [ "$attempt" -lt "$max_attempts" ]; then
            echo "license check failed (attempt $attempt/$max_attempts), retrying..." >&2
            attempt=$((attempt + 1))
            sleep 1
            continue
        fi
        printf '%s\n' "$modgen_output" >&2
        echo "error: GowinModgen license check failed after $max_attempts attempts" >&2
        exit 1
    fi

    if [ "$modgen_status" -ne 0 ]; then
        printf '%s\n' "$modgen_output" >&2
        echo "error: GowinModgen failed with exit status $modgen_status" >&2
        exit "$modgen_status"
    fi

    printf '%s\n' "$modgen_output"
    break
done

# Verify the generated Verilog.
for generated in serdes.v serdes_tmp.v; do
    if [ ! -s "$ip_out/$generated" ]; then
        echo "error: GowinModgen did not produce $ip_out/$generated" >&2
        exit 1
    fi
done
