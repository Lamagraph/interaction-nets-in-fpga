{-# LANGUAGE QuasiQuotes #-}
{-# LANGUAGE TemplateHaskellQuotes #-}

module Protocols.Ddr.GowinPll (
  gowinPll,
) where

import Clash.Annotations.Primitive
import Clash.Prelude

import Data.String.Interpolate (__i)

gowinPll ::
  (KnownDomain ref) =>
  Clock ref ->
  Reset ref ->
  Signal ref Bool ->
  (Clock mem, Signal ref Bool)
gowinPll clk rst pllStop =
  pllPrimitive clk (unsafeToActiveHigh rst) pllStop

-- Keep reset conversion and its KnownDomain dictionary outside the primitive.
pllPrimitive ::
  Clock ref -> -- ARG[0]: clkin and init_clk
  Signal ref Bool -> -- ARG[1]: reset (already active high)
  Signal ref Bool -> -- ARG[2]: enclk3 (controller pll_stop feedback)
  ( Clock mem -- SEL[0]: clkout3
  , Signal ref Bool -- SEL[1]: lock
  )
pllPrimitive !_ !_ !_ =
  ( noModel -- SEL[0]: clkout3
  , noModel -- SEL[1]: lock
  )
 where
  noModel :: a
  noModel = errorX "Gowin PLL synthesis-only primitive has no simulation model"
{-# OPAQUE pllPrimitive #-}
{-# ANN pllPrimitive hasBlackBox #-}
{-# ANN
  pllPrimitive
  ( InlineYamlPrimitive
      [Verilog, SystemVerilog]
      [__i|
        BlackBox:
          kind: Declaration
          name: Protocols.Ddr.GowinPll.pllPrimitive
          template: |-
            // pllPrimitive begin

            wire ~GENSYM[memory_clk][1];
            wire ~GENSYM[pll_lock][2];
            assign ~RESULT = {~SYM[1], ~SYM[2]};

            Gowin_PLL ~GENSYM[pll_ip][0] (
              .clkin    (~ARG[0]),
              .init_clk (~ARG[0]),
              .clkout0  (),
              .clkout1  (),
              .clkout2  (),
              .clkout3  (~SYM[1]),
              .enclk0   (1'b1),
              .enclk1   (1'b1),
              .enclk2   (1'b1),
              .enclk3   (~ARG[2]),
              .lock     (~SYM[2]),
              .reset    (~ARG[1])
            );
            // pllPrimitive end
      |]
  )
  #-}
