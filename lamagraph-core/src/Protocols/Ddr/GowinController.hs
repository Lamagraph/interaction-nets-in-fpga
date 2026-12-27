{-# LANGUAGE QuasiQuotes #-}
{-# LANGUAGE TemplateHaskellQuotes #-}

module Protocols.Ddr.GowinController (
  gowinControllerDdr,
) where

import Clash.Annotations.Primitive
import Clash.Prelude

import Data.String.Interpolate (__i)
import qualified Protocols.Axi.HelperMM as Axi
import Protocols.Ddr.Helper

gowinControllerDdr ::
  (KnownDomain ref) =>
  Clock ref ->
  Clock mem ->
  Reset ref ->
  Signal ref Bool ->
  Signal ui DdrControl ->
  Signal ui DdrAxiOut ->
  BiSignalIn 'Floating mem 32 ->
  BiSignalIn 'Floating mem 4 ->
  BiSignalIn 'Floating mem 4 ->
  ( Clock ui
  , Signal ref Bool
  , Signal ui DdrStatus
  , Signal ui DdrAxiIn
  , Signal mem DdrPins
  , BiSignalOut 'Floating mem 32
  , BiSignalOut 'Floating mem 4
  , BiSignalOut 'Floating mem 4
  )
gowinControllerDdr clk memoryClk rst pllLock control axi dq dqs dqsN =
  (uiClk, pllStop, status, response, pins, dqOut, dqsOut, dqsNOut)
 where
  ( uiClk
    , pllStop
    , resetOut
    , calibrated
    , awReady
    , wReady
    , bValid
    , bResp
    , bId
    , arReady
    , rValid
    , rData
    , rResp
    , rId
    , rLast
    , srAck
    , refAck
    , addr
    , ba
    , csN
    , rasN
    , casN
    , weN
    , ddrClock
    , ddrClockN
    , cke
    , odt
    , resetN
    , dqm
    , dqOut
    , dqsOut
    , dqsNOut
    ) =
      ddrPrimitive
        clk
        memoryClk
        (unsafeToActiveLow rst)
        pllLock
        (Axi.awvalid <$> axi)
        (Axi.awid <$> axi)
        (Axi.awaddr <$> axi)
        (Axi.awlen <$> axi)
        (Axi.awsize <$> axi)
        (Axi.awburst <$> axi)
        (Axi.wvalid <$> axi)
        (Axi.wdata <$> axi)
        (Axi.wstrb <$> axi)
        (Axi.wlast <$> axi)
        (Axi.bready <$> axi)
        (Axi.arvalid <$> axi)
        (Axi.arid <$> axi)
        (Axi.araddr <$> axi)
        (Axi.arlen <$> axi)
        (Axi.arsize <$> axi)
        (Axi.arburst <$> axi)
        (Axi.rready <$> axi)
        (selfRefreshRequest <$> control)
        (refreshRequest <$> control)
        (burst <$> control)
        dq
        dqs
        dqsN
  status = DdrStatus <$> resetOut <*> calibrated <*> srAck <*> refAck
  response =
    makeResponse
      <$> awReady
      <*> wReady
      <*> bValid
      <*> bId
      <*> bResp
      <*> arReady
      <*> rValid
      <*> rId
      <*> rData
      <*> rResp
      <*> rLast
  makeResponse awr wr bv bi br arr rv ri rd rr rl =
    Axi.Axi4S2M
      { Axi.awready = awr
      , Axi.wready = wr
      , Axi.bvalid = bv
      , Axi.bid = bi
      , Axi.bresp = br
      , Axi.buser = 0
      , Axi.arready = arr
      , Axi.rvalid = rv
      , Axi.rid = ri
      , Axi.rdata = rd
      , Axi.rresp = rr
      , Axi.rlast = rl
      , Axi.ruser = 0
      }
  pins =
    DdrPins
      <$> addr
      <*> ba
      <*> csN
      <*> rasN
      <*> casN
      <*> weN
      <*> ddrClock
      <*> ddrClockN
      <*> cke
      <*> odt
      <*> resetN
      <*> dqm

-- Flat ports keep the blackbox independent of AXI/status record packing.
ddrPrimitive ::
  Clock ref -> -- ARG[0]: clk
  Clock mem -> -- ARG[1]: memory_clk
  Signal ref Bool -> -- ARG[2]: rst_n (already active low)
  Signal ref Bool -> -- ARG[3]: pll_lock
  Signal ui Bool -> -- ARG[4]: s_axi_awvalid
  Signal ui (BitVector 4) -> -- ARG[5]: s_axi_awid
  Signal ui (BitVector 30) -> -- ARG[6]: s_axi_awaddr
  Signal ui (BitVector 8) -> -- ARG[7]: s_axi_awlen
  Signal ui (BitVector 3) -> -- ARG[8]: s_axi_awsize
  Signal ui (BitVector 2) -> -- ARG[9]: s_axi_awburst
  Signal ui Bool -> -- ARG[10]: s_axi_wvalid
  Signal ui (BitVector 256) -> -- ARG[11]: s_axi_wdata
  Signal ui (BitVector 32) -> -- ARG[12]: s_axi_wstrb
  Signal ui Bool -> -- ARG[13]: s_axi_wlast
  Signal ui Bool -> -- ARG[14]: s_axi_bready
  Signal ui Bool -> -- ARG[15]: s_axi_arvalid
  Signal ui (BitVector 4) -> -- ARG[16]: s_axi_arid
  Signal ui (BitVector 30) -> -- ARG[17]: s_axi_araddr
  Signal ui (BitVector 8) -> -- ARG[18]: s_axi_arlen
  Signal ui (BitVector 3) -> -- ARG[19]: s_axi_arsize
  Signal ui (BitVector 2) -> -- ARG[20]: s_axi_arburst
  Signal ui Bool -> -- ARG[21]: s_axi_rready
  Signal ui Bool -> -- ARG[22]: sr_req
  Signal ui Bool -> -- ARG[23]: ref_req
  Signal ui Bool -> -- ARG[24]: burst
  BiSignalIn 'Floating mem 32 -> -- ARG[25]: IO_ddr_dq
  BiSignalIn 'Floating mem 4 -> -- ARG[26]: IO_ddr_dqs
  BiSignalIn 'Floating mem 4 -> -- ARG[27]: IO_ddr_dqs_n
  ( Clock ui -- SEL[0]: clk_out
  , Signal ref Bool -- SEL[1]: pll_stop
  , Signal ui Bool -- SEL[2]: ddr_rst
  , Signal ui Bool -- SEL[3]: init_calib_complete
  , Signal ui Bool -- SEL[4]: s_axi_awready
  , Signal ui Bool -- SEL[5]: s_axi_wready
  , Signal ui Bool -- SEL[6]: s_axi_bvalid
  , Signal ui (BitVector 2) -- SEL[7]: s_axi_bresp
  , Signal ui (BitVector 4) -- SEL[8]: s_axi_bid
  , Signal ui Bool -- SEL[9]: s_axi_arready
  , Signal ui Bool -- SEL[10]: s_axi_rvalid
  , Signal ui (BitVector 256) -- SEL[11]: s_axi_rdata
  , Signal ui (BitVector 2) -- SEL[12]: s_axi_rresp
  , Signal ui (BitVector 4) -- SEL[13]: s_axi_rid
  , Signal ui Bool -- SEL[14]: s_axi_rlast
  , Signal ui Bool -- SEL[15]: sr_ack
  , Signal ui Bool -- SEL[16]: ref_ack
  , Signal mem (BitVector 15) -- SEL[17]: O_ddr_addr
  , Signal mem (BitVector 3) -- SEL[18]: O_ddr_ba
  , Signal mem Bit -- SEL[19]: O_ddr_cs_n
  , Signal mem Bit -- SEL[20]: O_ddr_ras_n
  , Signal mem Bit -- SEL[21]: O_ddr_cas_n
  , Signal mem Bit -- SEL[22]: O_ddr_we_n
  , Signal mem Bit -- SEL[23]: O_ddr_clk
  , Signal mem Bit -- SEL[24]: O_ddr_clk_n
  , Signal mem Bit -- SEL[25]: O_ddr_cke
  , Signal mem Bit -- SEL[26]: O_ddr_odt
  , Signal mem Bit -- SEL[27]: O_ddr_reset_n
  , Signal mem (BitVector 4) -- SEL[28]: O_ddr_dqm
  , BiSignalOut 'Floating mem 32
  , BiSignalOut 'Floating mem 4
  , BiSignalOut 'Floating mem 4
  )
ddrPrimitive !_ !_ !_ !_ !_ !_ !_ !_ !_ !_ !_ !_ !_ !_ !_ !_ !_ !_ !_ !_ !_ !_ !_ !_ !_ !_ !_ !_ =
  ( noModel -- SEL[0]: clk_out
  , noModel -- SEL[1]: pll_stop
  , noModel -- SEL[2]: ddr_rst
  , noModel -- SEL[3]: init_calib_complete
  , noModel -- SEL[4]: s_axi_awready
  , noModel -- SEL[5]: s_axi_wready
  , noModel -- SEL[6]: s_axi_bvalid
  , noModel -- SEL[7]: s_axi_bresp
  , noModel -- SEL[8]: s_axi_bid
  , noModel -- SEL[9]: s_axi_arready
  , noModel -- SEL[10]: s_axi_rvalid
  , noModel -- SEL[11]: s_axi_rdata
  , noModel -- SEL[12]: s_axi_rresp
  , noModel -- SEL[13]: s_axi_rid
  , noModel -- SEL[14]: s_axi_rlast
  , noModel -- SEL[15]: sr_ack
  , noModel -- SEL[16]: ref_ack
  , noModel -- SEL[17]: O_ddr_addr
  , noModel -- SEL[18]: O_ddr_ba
  , noModel -- SEL[19]: O_ddr_cs_n
  , noModel -- SEL[20]: O_ddr_ras_n
  , noModel -- SEL[21]: O_ddr_cas_n
  , noModel -- SEL[22]: O_ddr_we_n
  , noModel -- SEL[23]: O_ddr_clk
  , noModel -- SEL[24]: O_ddr_clk_n
  , noModel -- SEL[25]: O_ddr_cke
  , noModel -- SEL[26]: O_ddr_odt
  , noModel -- SEL[27]: O_ddr_reset_n
  , noModel -- SEL[28]: O_ddr_dqm
  , noModel
  , noModel
  , noModel
  )
 where
  noModel :: a
  noModel = errorX "Gowin DDR controller synthesis-only primitive has no simulation model"
{-# OPAQUE ddrPrimitive #-}
{-# ANN ddrPrimitive hasBlackBox #-}
{-# ANN
  ddrPrimitive
  ( InlineYamlPrimitive
      [Verilog, SystemVerilog]
      [__i|
        BlackBox:
          kind: Declaration
          name: Protocols.Ddr.GowinController.ddrPrimitive
          template: |-
            // ddrPrimitive begin

            wire         ~GENSYM[ui_clk][1];
            wire         ~GENSYM[pll_stop][2];
            wire         ~GENSYM[ddr_rst][3];
            wire         ~GENSYM[calibrated][4];
            wire         ~GENSYM[awready][5];
            wire         ~GENSYM[wready][6];
            wire         ~GENSYM[bvalid][7];
            wire [1:0]   ~GENSYM[bresp][8];
            wire [3:0]   ~GENSYM[bid][9];
            wire         ~GENSYM[arready][10];
            wire         ~GENSYM[rvalid][11];
            wire [255:0] ~GENSYM[rdata][12];
            wire [1:0]   ~GENSYM[rresp][13];
            wire [3:0]   ~GENSYM[rid][14];
            wire         ~GENSYM[rlast][15];
            wire         ~GENSYM[sr_ack][16];
            wire         ~GENSYM[ref_ack][17];
            wire [14:0]  ~GENSYM[ddr_addr][18];
            wire [2:0]   ~GENSYM[ddr_ba][19];
            wire         ~GENSYM[ddr_cs_n][20];
            wire         ~GENSYM[ddr_ras_n][21];
            wire         ~GENSYM[ddr_cas_n][22];
            wire         ~GENSYM[ddr_we_n][23];
            wire         ~GENSYM[ddr_clk][24];
            wire         ~GENSYM[ddr_clk_n][25];
            wire         ~GENSYM[ddr_cke][26];
            wire         ~GENSYM[ddr_odt][27];
            wire         ~GENSYM[ddr_reset_n][28];
            wire [3:0]   ~GENSYM[ddr_dqm][29];
            assign ~RESULT = {~SYM[1], ~SYM[2], ~SYM[3], ~SYM[4], ~SYM[5], ~SYM[6], ~SYM[7], ~SYM[8], ~SYM[9], ~SYM[10], ~SYM[11], ~SYM[12], ~SYM[13], ~SYM[14], ~SYM[15], ~SYM[16], ~SYM[17], ~SYM[18], ~SYM[19], ~SYM[20], ~SYM[21], ~SYM[22], ~SYM[23], ~SYM[24], ~SYM[25], ~SYM[26], ~SYM[27], ~SYM[28], ~SYM[29]};

            DDR3_Memory_Interface_Top ~GENSYM[ddr3_controller_ip][0] (
              .clk                 (~ARG[0]),
              .memory_clk          (~ARG[1]),
              .rst_n               (~ARG[2]),
              .pll_lock            (~ARG[3]),
              .clk_out             (~SYM[1]),
              .pll_stop            (~SYM[2]),
              .ddr_rst             (~SYM[3]),
              .init_calib_complete (~SYM[4]),
              .s_axi_awvalid       (~ARG[4]),
              .s_axi_awready       (~SYM[5]),
              .s_axi_awid          (~ARG[5]),
              .s_axi_awaddr        (~ARG[6]),
              .s_axi_awlen         (~ARG[7]),
              .s_axi_awsize        (~ARG[8]),
              .s_axi_awburst       (~ARG[9]),
              .s_axi_wvalid        (~ARG[10]),
              .s_axi_wready        (~SYM[6]),
              .s_axi_wdata         (~ARG[11]),
              .s_axi_wstrb         (~ARG[12]),
              .s_axi_wlast         (~ARG[13]),
              .s_axi_bvalid        (~SYM[7]),
              .s_axi_bready        (~ARG[14]),
              .s_axi_bresp         (~SYM[8]),
              .s_axi_bid           (~SYM[9]),
              .s_axi_arvalid       (~ARG[15]),
              .s_axi_arready       (~SYM[10]),
              .s_axi_arid          (~ARG[16]),
              .s_axi_araddr        (~ARG[17]),
              .s_axi_arlen         (~ARG[18]),
              .s_axi_arsize        (~ARG[19]),
              .s_axi_arburst       (~ARG[20]),
              .s_axi_rvalid        (~SYM[11]),
              .s_axi_rready        (~ARG[21]),
              .s_axi_rdata         (~SYM[12]),
              .s_axi_rresp         (~SYM[13]),
              .s_axi_rid           (~SYM[14]),
              .s_axi_rlast         (~SYM[15]),
              .sr_req              (~ARG[22]),
              .ref_req             (~ARG[23]),
              .sr_ack              (~SYM[16]),
              .ref_ack             (~SYM[17]),
              .burst               (~ARG[24]),
              .O_ddr_addr          (~SYM[18]),
              .O_ddr_ba            (~SYM[19]),
              .O_ddr_cs_n          (~SYM[20]),
              .O_ddr_ras_n         (~SYM[21]),
              .O_ddr_cas_n         (~SYM[22]),
              .O_ddr_we_n          (~SYM[23]),
              .O_ddr_clk           (~SYM[24]),
              .O_ddr_clk_n         (~SYM[25]),
              .O_ddr_cke           (~SYM[26]),
              .O_ddr_odt           (~SYM[27]),
              .O_ddr_reset_n       (~SYM[28]),
              .O_ddr_dqm           (~SYM[29]),
              .IO_ddr_dq           (~ARG[25]),
              .IO_ddr_dqs          (~ARG[26]),
              .IO_ddr_dqs_n        (~ARG[27])
            );
            // ddrPrimitive end
      |]
  )
  #-}
