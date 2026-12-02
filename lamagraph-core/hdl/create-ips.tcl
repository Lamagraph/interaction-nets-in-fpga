if {![info exists SRC_DIR]} {
    set SRC_DIR "src"
}

proc make_ip {name module file config} {
    global SRC_DIR

    puts "INFO: create_ipc $name -> $SRC_DIR/$file"
    set ip_dir [file join $SRC_DIR $file]
    if {[file isdirectory $ip_dir]} {
        file delete -force $ip_dir
    }

    if {[catch {create_ipc -name $name -module_name $module \
            -language Verilog -file_name $file -force} err]} {
        error "create_ipc $module failed: $err"
    }

    set obj [get_ips $module]

    if {[llength $config]} {
        if {[catch {set_property -dict $config $obj} err]} {
            puts "WARNING: $module: $err"
        }
    }

    if {[catch {generate_target $obj} err]} {
        error "generate_target $module failed: $err"
    }

    set verilog [file join $SRC_DIR $file "$file.v"]
    if {![file exists $verilog]} {
        error "generate_target $module did not write $verilog"
    }
    puts "INFO: $module generated"
}

make_ip clock_plladv Gowin_PLL gowin_pll [list \
    CONFIG.CLKIN_FREQ            50.000 \
    CONFIG.CLKOUT0_FREQ          50.000 \
    CONFIG.CLKOUT1_EN            true \
    CONFIG.CLKOUT1_FREQ          100.000 \
    CONFIG.CLKOUT2_EN            true \
    CONFIG.CLKOUT2_FREQ          200.000 \
    CONFIG.CLKOUT3_EN            true \
    CONFIG.CLKOUT3_FREQ          400.000 \
    CONFIG.PLL_Reset             true \
    CONFIG.LOCK_EN               true \
    CONFIG.Clock_Enable_Ports    true]

make_ip ddr3 DDR3_Memory_Interface_Top ddr3_memory_interface [list \
    CONFIG.User_Interface            Controller \
    CONFIG.Memory_Type               Components \
    CONFIG.Memory_Clock              400 \
    CONFIG.CLK_Ratio                 1:4 \
    CONFIG.Dq_Width                  32 \
    CONFIG.Dram_Width                16 \
    CONFIG.Rank_Address              1 \
    CONFIG.Bank_Address              3 \
    CONFIG.Row_Address               15 \
    CONFIG.Column_Address            10 \
    CONFIG.Burst_Type                SEQ \
    CONFIG.CAS_Latency               5 \
    CONFIG.CW_Latency                5 \
    CONFIG.Additive_Latency          0 \
    CONFIG.Rtt_Nom                   40 \
    CONFIG.Rtt_Wr                    OFF \
    CONFIG.Addr_Cmd_Mode             1T \
    CONFIG.OUTPUT_DRV                LOW \
    CONFIG.User_Refresh              false \
    CONFIG.tRTP_Period               7500 \
    CONFIG.tRP_Period                12500 \
    CONFIG.tWTR_Period               7500 \
    CONFIG.tRC_Period                55000 \
    CONFIG.tRAS_Period               37500 \
    CONFIG.tRCD_Period               12500 \
    CONFIG.tFAW_Period               40000 \
    CONFIG.tRRD_Period               7500 \
    CONFIG.tCKE_Period               75000 \
    CONFIG.tREFI_Period              7800000 \
    CONFIG.tRFC_Period               160000 \
    CONFIG.tDLLK                     512 \
    CONFIG.Debug_Port_Enable         false \
    CONFIG.MC_BSRAM                  true \
    CONFIG.MC_SSRAM                  false \
    CONFIG.MC_REG                    false \
    CONFIG.AXI4_Interface            true \
    CONFIG.ID_Width                  4 \
    CONFIG.Arbitration_Mode          Mode4 \
    CONFIG.AXI_BSRAN                 true \
    CONFIG.AXI_SSRAM                 false \
    CONFIG.AXI_REG                   false]
