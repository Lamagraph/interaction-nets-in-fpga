#!/usr/bin/env bash
# =============================================================================
# Clash -> IP cores -> Gowin project -> place & route -> flash.
#
#   -m, --mode MODE    all (default), create, update, or load
#   --ddr3             generate the DDR3 controller and PLL; selects Core.Core2L
#   --pcie             generate SerDes and the PCIe SGDMA
#   --uart             generate the UART master
#
# Modules:
#   Core.Core          uncached BRAM top; no --ddr3
#   Core.Core2L       cached DDR top; requires --ddr3
#
# Modes:
#   update  regenerate the Clash HDL only
#   create  generate the HDL and IPs and create the project (no PnR)
#   load    flash an existing project and capture UART output
#   all     create, then PnR, flash and capture UART output
#
# Usage:
#   GOWIN_IDE=/path/to/Gowin_EDA/IDE ./gprj-processor.sh [-h] [-m MODE]
#       [--ddr3] [--pcie] [--uart] <clash-module> <board> <project>
# =============================================================================
set -euo pipefail

usage() { sed -n '2,/^# =====/p' "${BASH_SOURCE[0]}" | sed '$d' | sed 's/^# \{0,1\}//'; }

# Parse arguments.
mode="all"
ddr3="false"
pcie="false"
uart="false"

if ! OPTIONS=$(getopt -o hm: -l help,mode:,ddr3,pcie,uart -n "$0" -- "$@"); then
    usage
    exit 2
fi

eval set -- "$OPTIONS"

while true; do
    case "$1" in
    -m | --mode)
        case "$2" in
        all | create | load | update)
            mode="$2"
            shift 2
            ;;
        *)
            echo "error: wrong mode '$2' (all, create, load or update)" >&2
            exit 2
            ;;
        esac
        ;;
    --ddr3)
        ddr3="true"
        shift
        ;;
    --pcie)
        pcie="true"
        shift
        ;;
    --uart)
        uart="true"
        shift
        ;;
    -h | --help)
        usage
        exit 0
        ;;
    --)
        shift
        break
        ;;
    *)
        echo "error: unknown option '$1'"
        usage
        exit 2
        ;;
    esac
done
if [ $# -ne 3 ]; then
    usage >&2
    exit 2
fi

clashModule="$1"
board="$2"
gprjName="$3"

# Fail before any expensive work if the board cannot host the requested IPs.
case "$board" in
primer25 | mega138) ;;
*)
    echo "error: unknown board '$board' (primer25 or mega138)" >&2
    exit 2
    ;;
esac
if [ "$board" = "primer25" ] && { [ "$ddr3" = "true" ] || [ "$pcie" = "true" ]; }; then
    echo "error: primer25 supports neither --ddr3 nor --pcie" >&2
    exit 2
fi

# Build the Clash HDL.
case "$ddr3:$clashModule" in
true:Core.Core2L | false:Core.Core) ;;
true:*)
    echo "error: --ddr3 requires the Core.Core2L module" >&2
    exit 2
    ;;
false:Core.Core2L)
    echo "error: Core.Core2L requires --ddr3" >&2
    exit 2
    ;;
esac

run_clash() {
    mkdir -p "$gprjName/src"
    stack run -- clash "$clashModule" --systemverilog \
        -fclash-clear -fclash-hdldir "$gprjName/src"
}

if [ "$mode" = "update" ]; then
    run_clash
    exit 0
fi

# Resolve the Gowin IDE.
ide="${GOWIN_IDE:-}"
if [ -z "$ide" ] || [ ! -x "$ide/bin/gw_sh" ]; then
    echo "error: set GOWIN_IDE to the IDE directory that contains bin/gw_sh" >&2
    exit 1
fi
export GOWIN_IDE="$ide"

gowin_env() {
    export DYLD_FRAMEWORK_PATH="$ide/lib${DYLD_FRAMEWORK_PATH:+:$DYLD_FRAMEWORK_PATH}"
    export DYLD_LIBRARY_PATH="$ide/lib:$ide/plugins/ide${DYLD_LIBRARY_PATH:+:$DYLD_LIBRARY_PATH}"
    export LD_LIBRARY_PATH="$ide/lib:$ide/plugins/ide${LD_LIBRARY_PATH:+:$LD_LIBRARY_PATH}"
}

# Helpers.
mkdir -p "$gprjName"
log="$gprjName/build.log"

run_gw_sh() {
    gowin_env
    local attempt=1 max_attempts=3 status
    while :; do
        set +e
        "$ide/bin/gw_sh" "$@" 2>&1 | tee "$log"
        status=${PIPESTATUS[0]}
        set -e
        if [ "$attempt" -lt "$max_attempts" ] &&
            grep -qi 'license verification failed' "$log"; then
            echo "license check failed (attempt $attempt/$max_attempts), retrying..." >&2
            attempt=$((attempt + 1))
            sleep 1
            continue
        fi
        if grep -qi 'license verification failed' "$log"; then
            echo "error: license check failed after $max_attempts attempts" >&2
            return 1
        fi
        return "$status"
    done
}

gen_ips() {
    if [ "$pcie" = "true" ]; then
        hdl/gen-serdes.sh --out "$gprjName/src"
        hdl/gen-ip.sh hdl/Pcie/Gowin_pcie_sgdma --out "$gprjName/src"
    fi
    if [ "$uart" = "true" ]; then
        hdl/gen-ip.sh hdl/Uart/Gowin_uart_master --out "$gprjName/src"
    fi
}

capture_uart() {
    # timeout 10 minicom -D /dev/ttyUSB0 -H --baud 9600 -C uart_data_"$(date +%Y-%m-%d_%H:%M)"
    # timeout 10 minicom -D /dev/cu.usbserial-20231025151 -H --baud 9600 -C uart_data_"$(date +%Y-%m-%d_%H:%M)"
    timeout 10 minicom -D /dev/cu.usbserial-0001 -H --baud 9600 -C uart_data_"$(date +%Y-%m-%d_%H:%M)"
}

tcl_args=(-name "$gprjName" -board "$board" -module "$clashModule")
[ "$ddr3" = "false" ] || tcl_args+=(-ddr3)
[ "$pcie" = "false" ] || tcl_args+=(-pcie)
[ "$uart" = "false" ] || tcl_args+=(-uart)

case $mode in
create)
    run_clash
    gen_ips
    run_gw_sh hdl/make-project.tcl "${tcl_args[@]}"
    ;;
load)
    openFPGALoader "$gprjName"/impl/pnr/"$gprjName".fs
    capture_uart
    ;;
all)
    run_clash
    gen_ips
    run_gw_sh hdl/make-project.tcl "${tcl_args[@]}"
    run_gw_sh hdl/run-pnr.tcl "$gprjName"
    openFPGALoader "$gprjName"/impl/pnr/"$gprjName".fs
    capture_uart
    ;;
esac
