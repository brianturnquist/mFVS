!=========================================!
!   Initialize volume equation defaults   !
!=========================================!
! WS $Id$
! Checked home of CUBRDS_WS (MOD12f). Internal callers import it from this
! module, so the compiler checks their arguments; ws/cubrds_ws.f90 keeps the
! legacy external procedure.
module CUBRDS_WS_MOD
  use NATIVE_EXTENTS_MOD, only: MAXSP_TABLE => MAXSP_WS
  implicit none
  private
  public :: CUBRDS_WS

contains

  subroutine CUBRDS_WS
    !  FORMERLY BLOCK DATA CUBRDS (SP07): ITS DATA STATEMENTS ARE NOW
    !  ASSIGNMENTS, RUN ONCE PER PROCESS BY THE VARIANT'S BLKINIT.
    use VOLSTD_MOD, only: IBTRAN, ICTRAN, BFVEQL, BFVEQS, BTRAN, CFVEQL, CFVEQS, CTRAN
    implicit none

    !  DEFAULT PARAMETERS FOR THE CUBIC AND BOARD FOOT VOLUME EQUATIONS.

    ! Common blocks
    include 'PRGPRM.f90'

    !     SPECIES LIST FOR WESTERN SIERRAS VARIANT.

    !     1 = SUGAR PINE (SP)                   PINUS LAMBERTIANA
    !     2 = DOUGLAS-FIR (DF)                  PSEUDOTSUGA MENZIESII
    !     3 = WHITE FIR (WF)                    ABIES CONCOLOR
    !     4 = GIANT SEQUOIA (GS)                SEQUOIADENDRON GIGANTEAUM
    !     5 = INCENSE CEDAR (IC)                LIBOCEDRUS DECURRENS
    !     6 = JEFFREY PINE (JP)                 PINUS JEFFREYI
    !     7 = CALIFORNIA RED FIR (RF)           ABIES MAGNIFICA
    !     8 = PONDEROSA PINE (PP)               PINUS PONDEROSA
    !     9 = LODGEPOLE PINE (LP)               PINUS CONTORTA
    !    10 = WHITEBARK PINE (WB)               PINUS ALBICAULIS
    !    11 = WESTERN WHITE PINE (WP)           PINUS MONTICOLA
    !    12 = SINGLELEAF PINYON (PM)            PINUS MONOPHYLLA
    !    13 = PACIFIC SILVER FIR (SF)           ABIES AMABILIS
    !    14 = KNOBCONE PINE (KP)                PINUS ATTENUATA
    !    15 = FOXTAIL PINE (FP)                 PINUS BALFOURIANA
    !    16 = COULTER PINE (CP)                 PINUS COULTERI
    !    17 = LIMBER PINE (LM)                  PINUS FLEXILIS
    !    18 = MONTEREY PINE (MP)                PINUS RADIATA
    !    19 = GRAY PINE (GP)                    PINUS SABINIANA
    !         (OR CALIFORNIA FOOTHILL PINE)
    !    20 = WASHOE PINE (WE)                  PINUS WASHOENSIS
    !    21 = GREAT BASIN BRISTLECONE PINE (GB) PINUS LONGAEVA
    !    22 = BIGCONE DOUGLAS-FIR (BD)          PSEUDOTSUGA MACROCARPA
    !    23 = REDWOOD (RW)                      SEQUOIA SEMPERVIRENS
    !    24 = MOUNTAIN HEMLOCK (MH)             TSUGA MERTENSIANA
    !    25 = WESTERN JUNIPER (WJ)              JUNIPERUS OCIDENTALIS
    !    26 = UTAH JUNIPER (UJ)                 JUNIPERUS OSTEOSPERMA
    !    27 = CALIFORNIA JUNIPER (CJ)           JUNIPERUS CALIFORNICA
    !    28 = CALIFORNIA LIVE OAK (LO)          QUERCUS AGRIFOLIA
    !    29 = CANYON LIVE OAK (CY)              QUERCUS CHRYSOLEPSIS
    !    30 = BLUE OAK (BL)                     QUERCUS DOUGLASII
    !    31 = CALIFORNIA BLACK OAK (BO)         QUERQUS KELLOGGII
    !    32 = VALLEY OAK (VO)                   QUERCUS LOBATA
    !         (OR CALIFORNIA WHITE OAK)
    !    33 = INTERIOR LIVE OAK (IO)            QUERCUS WISLIZENI
    !    34 = TANOAK (TO)                       LITHOCARPUS DENSIFLORUS
    !    35 = GIANT CHINQUAPIN (GC)             CHRYSOLEPIS CHRYSOPHYLLA
    !    36 = QUAKING ASPEN (AS)                POPULUS TREMULOIDES
    !    37 = CALIFORNIA-LAUREL (CL)            UMBELLULARIA CALIFORNICA
    !    38 = PACIFIC MADRONE (MA)              ARBUTUS MENZIESII
    !    39 = PACIFIC DOGWOOD (DG)              CORNUS NUTTALLII
    !    40 = BIGLEAF MAPLE (BM)                ACER MACROPHYLLUM
    !    41 = CURLLEAF MOUNTAIN-MAHOGANY (MC)   CERCOCARPUS LEDIFOLIUS
    !    42 = OTHER SOFTWOODS (OS)
    !    43 = OTHER HARDWOODS (OH)

    !  SURROGATE EQUATION ASSIGNMENT:

    !    FROM EXISTING WS EQUATIONS --
    !      USE 1(SP) FOR 11(WP) AND 24(MH)
    !      USE 2(DF) FOR 22(BD)
    !      USE 3(WF) FOR 13(SF)
    !      USE 4(GS) FOR 23(RW)
    !      USE 8(PP) FOR 18(MP)
    !      USE 34(TO) FOR 35(GC), 36(AS), 37(CL), 38(MA), AND 39(DG)
    !      USE 31(BO) FOR 28(LO), 29(CY), 30(BL), 32(VO), 33(IO), 40(BM), AND
    !                     43(OH)

    !    FROM CA VARIANT --
    !      USE CA11(KP) FOR 12(PM), 14(KP), 15(FP), 16(CP), 17(LM), 19(GP), 20(WE),
    !                       25(WJ), 26(WJ), AND 27(CJ)
    !      USE CA12(LP) FOR 9(LP) AND 10(WB)

    !    FROM SO VARIANT --
    !      USE SO30(MC) FOR 41(MC)

    !    FROM UT VARIANT --
    !      USE UT17(GB) FOR 21(GB)

    !  COEFFICIENTS FOR CUBIC FOOT VOLUME FOR TREES THAT ARE SMALLER THAN
    !  THE TRANSITION SIZE

    CFVEQS(1:7,1:10) = reshape([real :: &
         &0.0,      0.0,     0.0,     0.0,     0.0,     0.0,    0.0,&
         &0.0,      0.0,     0.0,     0.0,     0.0,     0.0,    0.0,&
         &0.0,      0.0,     0.0,     0.0,     0.0,     0.0,    0.0,&
         &0.0,      0.0,     0.0,     0.0,     0.0,     0.0,    0.0,&
         &0.0,      0.0,     0.0,     0.0,     0.0,     0.0,    0.0,&
         &0.0,      0.0,     0.0,     0.0,     0.0,     0.0,    0.0,&
         &0.0,      0.0,     0.0,     0.0,     0.0,     0.0,    0.0,&
         &0.0,      0.0,     0.0,     0.0,     0.0,     0.0,    0.0,&
         &0.0,      0.0,     0.0,     0.0,     0.0,     0.0,    0.0,&
         &0.0,      0.0,     0.0,     0.0,     0.0,     0.0,    0.0], shape(CFVEQS(1:7,1:10)))
    CFVEQS(1:7,11:20) = reshape([real :: &
         &0.0,      0.0,     0.0,     0.0,     0.0,     0.0,    0.0,&
         &0.0,      0.0,     0.0,     0.0,     0.0,     0.0,    0.0,&
         &0.0,      0.0,     0.0,     0.0,     0.0,     0.0,    0.0,&
         &0.0,      0.0,     0.0,     0.0,     0.0,     0.0,    0.0,&
         &0.0,      0.0,     0.0,     0.0,     0.0,     0.0,    0.0,&
         &0.0,      0.0,     0.0,     0.0,     0.0,     0.0,    0.0,&
         &0.0,      0.0,     0.0,     0.0,     0.0,     0.0,    0.0,&
         &0.0,      0.0,     0.0,     0.0,     0.0,     0.0,    0.0,&
         &0.0,      0.0,     0.0,     0.0,     0.0,     0.0,    0.0,&
         &0.0,      0.0,     0.0,     0.0,     0.0,     0.0,    0.0], shape(CFVEQS(1:7,11:20)))
    CFVEQS(1:7,21:30) = reshape([real :: &
         &0.0,      0.0,     0.0,     0.0,     0.0,     0.0,    0.0,&
         &0.0,      0.0,     0.0,     0.0,     0.0,     0.0,    0.0,&
         &0.0,      0.0,     0.0,     0.0,     0.0,     0.0,    0.0,&
         &0.0,      0.0,     0.0,     0.0,     0.0,     0.0,    0.0,&
         &0.0,      0.0,     0.0,     0.0,     0.0,     0.0,    0.0,&
         &0.0,      0.0,     0.0,     0.0,     0.0,     0.0,    0.0,&
         &0.0,      0.0,     0.0,     0.0,     0.0,     0.0,    0.0,&
         &0.0,      0.0,     0.0,     0.0,     0.0,     0.0,    0.0,&
         &0.0,      0.0,     0.0,     0.0,     0.0,     0.0,    0.0,&
         &0.0,      0.0,     0.0,     0.0,     0.0,     0.0,    0.0], shape(CFVEQS(1:7,21:30)))
    CFVEQS(1:7,31:40) = reshape([real :: &
         &0.0,      0.0,     0.0,     0.0,     0.0,     0.0,    0.0,&
         &0.0,      0.0,     0.0,     0.0,     0.0,     0.0,    0.0,&
         &0.0,      0.0,     0.0,     0.0,     0.0,     0.0,    0.0,&
         &0.0,      0.0,     0.0,     0.0,     0.0,     0.0,    0.0,&
         &0.0,      0.0,     0.0,     0.0,     0.0,     0.0,    0.0,&
         &0.0,      0.0,     0.0,     0.0,     0.0,     0.0,    0.0,&
         &0.0,      0.0,     0.0,     0.0,     0.0,     0.0,    0.0,&
         &0.0,      0.0,     0.0,     0.0,     0.0,     0.0,    0.0,&
         &0.0,      0.0,     0.0,     0.0,     0.0,     0.0,    0.0,&
         &0.0,      0.0,     0.0,     0.0,     0.0,     0.0,    0.0], shape(CFVEQS(1:7,31:40)))
    CFVEQS(1:7,41:MAXSP_TABLE) = reshape([real :: &
         &0.0,      0.0,     0.0,     0.0,     0.0,     0.0,    0.0,&
         &0.0,      0.0,     0.0,     0.0,     0.0,     0.0,    0.0,&
         &0.0,      0.0,     0.0,     0.0,     0.0,     0.0,    0.0], shape(CFVEQS(1:7,41:MAXSP_TABLE)))

    !  COEFFICIENTS FOR CUBIC FOOT VOLUME FOR TREES THAT ARE LARGER THAN
    !  THE TRANSITION SIZE

    CFVEQL(1:7,1:10) = reshape([real :: &
         &0.0,      0.0,     0.0,     0.0,0.002321,  2.1126, 0.8635,&
         &0.0,      0.0,     0.0,     0.0,0.001387,  1.8332, 1.1602,&
         &0.0,      0.0,     0.0,     0.0,0.001662,  1.9203, 1.0802,&
         &0.0,      0.0,     0.0,     0.0,0.001271,  1.5442, 1.2981,&
         &0.0,      0.0,     0.0,     0.0,0.002980,  1.9023, 0.9114,&
         &0.0,      0.0,     0.0,     0.0,0.001385,  2.0022, 1.0598,&
         &0.0,      0.0,     0.0,     0.0,0.001514,  1.9271, 1.0884,&
         &0.0,      0.0,     0.0,     0.0,0.001385,  2.0022, 1.0598,&
         &0.0001,   0.0001,  0.0001,  0.0001,  0.0001,  0.0001, 0.0001,&
         &0.0001,   0.0001,  0.0001,  0.0001,  0.0001,  0.0001, 0.0001], shape(CFVEQL(1:7,1:10)))
    CFVEQL(1:7,11:20) = reshape([real :: &
         &0.0,      0.0,     0.0,     0.0,0.002321,  2.1126, 0.8635,&
         &0.0001,   0.0001,  0.0001,  0.0001,  0.0001,  0.0001, 0.0001,&
         &0.0,      0.0,     0.0,     0.0,0.001662,  1.9203, 1.0802,&
         &0.0001,   0.0001,  0.0001,  0.0001,  0.0001,  0.0001, 0.0001,&
         &0.0001,   0.0001,  0.0001,  0.0001,  0.0001,  0.0001, 0.0001,&
         &0.0001,   0.0001,  0.0001,  0.0001,  0.0001,  0.0001, 0.0001,&
         &0.0001,   0.0001,  0.0001,  0.0001,  0.0001,  0.0001, 0.0001,&
         &0.0,      0.0,     0.0,     0.0,0.001385,  2.0022, 1.0598,&
         &0.0001,   0.0001,  0.0001,  0.0001,  0.0001,  0.0001, 0.0001,&
         &0.0001,   0.0001,  0.0001,  0.0001,  0.0001,  0.0001, 0.0001], shape(CFVEQL(1:7,11:20)))
    CFVEQL(1:7,21:30) = reshape([real :: &
         &0.0,      0.0,     0.0,     0.0,     0.0,     0.0,    0.0,&
         &0.0,      0.0,     0.0,     0.0,0.001387,  1.8332, 1.1602,&
         &0.0,      0.0,     0.0,     0.0,0.001271,  1.5442, 1.2981,&
         &0.0,      0.0,     0.0,     0.0,0.002321,  2.1126, 0.8635,&
         &0.0001,   0.0001,  0.0001,  0.0001,  0.0001,  0.0001, 0.0001,&
         &0.0001,   0.0001,  0.0001,  0.0001,  0.0001,  0.0001, 0.0001,&
         &0.0001,   0.0001,  0.0001,  0.0001,  0.0001,  0.0001, 0.0001,&
         &0.0,      0.0,     0.0,     0.0,0.007054,  1.9744, 0.8503,&
         &0.0,      0.0,     0.0,     0.0,0.007054,  1.9744, 0.8503,&
         &0.0,      0.0,     0.0,     0.0,0.007054,  1.9744, 0.8503], shape(CFVEQL(1:7,21:30)))
    CFVEQL(1:7,31:40) = reshape([real :: &
         &0.0,      0.0,     0.0,     0.0,0.007054,  1.9744, 0.8503,&
         &0.0,      0.0,     0.0,     0.0,0.007054,  1.9744, 0.8503,&
         &0.0,      0.0,     0.0,     0.0,0.007054,  1.9744, 0.8503,&
         &0.0,      0.0,     0.0,     0.0,0.007054,  1.9744, 0.8503,&
         &0.0,      0.0,     0.0,     0.0,0.007054,  1.9744, 0.8503,&
         &0.0,      0.0,     0.0,     0.0,0.007054,  1.9744, 0.8503,&
         &0.0,      0.0,     0.0,     0.0,0.007054,  1.9744, 0.8503,&
         &0.0,      0.0,     0.0,     0.0,0.007054,  1.9744, 0.8503,&
         &0.0,      0.0,     0.0,     0.0,0.007054,  1.9744, 0.8503,&
         &0.0,      0.0,     0.0,     0.0,0.007054,  1.9744, 0.8503], shape(CFVEQL(1:7,31:40)))
    CFVEQL(1:7,41:MAXSP_TABLE) = reshape([real :: &
         &0.0,      0.0,     0.0, 0.00219,     0.0,     0.0,    0.0,&
         &0.0,      0.0,     0.0,     0.0,0.001385,  2.0022, 1.0598,&
         &0.0,      0.0,     0.0,     0.0,0.007054,  1.9744, 0.8503], shape(CFVEQL(1:7,41:MAXSP_TABLE)))

    !  FLAG IDENTIFYING THE SIZE TRANSITION VARIABLE; 0=D, 1=D2H

    ICTRAN(1:MAXSP_TABLE) = [integer :: &
         &0, 0, 0, 0, 0, 0, 0, 0, 0, 0,&
         &0, 0, 0, 0, 0, 0, 0, 0, 0, 0,&
         &0, 0, 0, 0, 0, 0, 0, 0, 0, 0,&
         &0, 0, 0, 0, 0, 0, 0, 0, 0, 0,&
         &0, 0, 0]

    !  TRANSITION SIZE.  TREES OF LARGER SIZE (D OR D2H) USE COEFFICIENTS
    !  FOR LARGER SIZE TREES.

    CTRAN(1:MAXSP_TABLE) = [real :: &
         &0.0,      0.0,     0.0,     0.0,     0.0,&
         &0.0,      0.0,     0.0,     0.0,     0.0,&
         &0.0,      0.0,     0.0,     0.0,     0.0,&
         &0.0,      0.0,     0.0,     0.0,     0.0,&
         &0.0,      0.0,     0.0,     0.0,     0.0,&
         &0.0,      0.0,     0.0,     0.0,     0.0,&
         &0.0,      0.0,     0.0,     0.0,     0.0,&
         &0.0,      0.0,     0.0,     0.0,     0.0,&
         &0.0,      0.0,     0.0]

    !  COEFFICIENTS FOR BOARD FOOT VOLUME FOR TREES THAT ARE SMALLER THAN
    !  THE TRANSITION SIZE

    BFVEQS(1:7,1:10) = reshape([real :: &
         &-29.790,      0.0,     0.0, 0.00997,     0.0,     0.0,    0.0,&
         &-25.332,      0.0,     0.0, 0.01003,     0.0,     0.0,    0.0,&
         &-34.127,      0.0,     0.0, 0.01293,     0.0,     0.0,    0.0,&
         &-37.314,      0.0,     0.0, 0.01203,     0.0,     0.0,    0.0,&
         &-10.742,      0.0,     0.0, 0.00878,     0.0,     0.0,    0.0,&
         &-11.851,      0.0,     0.0, 0.01149,     0.0,     0.0,    0.0,&
         &-11.403,      0.0,     0.0, 0.01011,     0.0,     0.0,    0.0,&
         &-50.340,      0.0,     0.0, 0.01201,     0.0,     0.0,    0.0,&
         &1.0,      1.0,     1.0,     1.0,     1.0,     1.0,    1.0,&
         &1.0,      1.0,     1.0,     1.0,     1.0,     1.0,    1.0], shape(BFVEQS(1:7,1:10)))
    BFVEQS(1:7,11:20) = reshape([real :: &
         &-29.790,      0.0,     0.0, 0.00997,     0.0,     0.0,    0.0,&
         &1.0,      1.0,     1.0,     1.0,     1.0,     1.0,    1.0,&
         &-34.127,      0.0,     0.0, 0.01293,     0.0,     0.0,    0.0,&
         &1.0,      1.0,     1.0,     1.0,     1.0,     1.0,    1.0,&
         &1.0,      1.0,     1.0,     1.0,     1.0,     1.0,    1.0,&
         &1.0,      1.0,     1.0,     1.0,     1.0,     1.0,    1.0,&
         &1.0,      1.0,     1.0,     1.0,     1.0,     1.0,    1.0,&
         &-50.340,      0.0,     0.0, 0.01201,     0.0,     0.0,    0.0,&
         &1.0,      1.0,     1.0,     1.0,     1.0,     1.0,    1.0,&
         &1.0,      1.0,     1.0,     1.0,     1.0,     1.0,    1.0], shape(BFVEQS(1:7,11:20)))
    BFVEQS(1:7,21:30) = reshape([real :: &
         &0.0,      0.0,     0.0,     0.0,     0.0,     0.0,    0.0,&
         &-25.332,      0.0,     0.0, 0.01003,     0.0,     0.0,    0.0,&
         &-37.314,      0.0,     0.0, 0.01203,     0.0,     0.0,    0.0,&
         &-29.790,      0.0,     0.0, 0.00997,     0.0,     0.0,    0.0,&
         &1.0,      1.0,     1.0,     1.0,     1.0,     1.0,    1.0,&
         &1.0,      1.0,     1.0,     1.0,     1.0,     1.0,    1.0,&
         &1.0,      1.0,     1.0,     1.0,     1.0,     1.0,    1.0,&
         &-8.085,      0.0,     0.0, 0.01208,     0.0,     0.0,    0.0,&
         &-8.085,      0.0,     0.0, 0.01208,     0.0,     0.0,    0.0,&
         &-8.085,      0.0,     0.0, 0.01208,     0.0,     0.0,    0.0], shape(BFVEQS(1:7,21:30)))
    BFVEQS(1:7,31:40) = reshape([real :: &
         &-8.085,      0.0,     0.0, 0.01208,     0.0,     0.0,    0.0,&
         &-8.085,      0.0,     0.0, 0.01208,     0.0,     0.0,    0.0,&
         &-8.085,      0.0,     0.0, 0.01208,     0.0,     0.0,    0.0,&
         &-37.314,      0.0,     0.0, 0.01203,     0.0,     0.0,    0.0,&
         &-37.314,      0.0,     0.0, 0.01203,     0.0,     0.0,    0.0,&
         &-37.314,      0.0,     0.0, 0.01203,     0.0,     0.0,    0.0,&
         &-37.314,      0.0,     0.0, 0.01203,     0.0,     0.0,    0.0,&
         &-37.314,      0.0,     0.0, 0.01203,     0.0,     0.0,    0.0,&
         &-37.314,      0.0,     0.0, 0.01203,     0.0,     0.0,    0.0,&
         &-8.085,      0.0,     0.0, 0.01208,     0.0,     0.0,    0.0], shape(BFVEQS(1:7,31:40)))
    BFVEQS(1:7,41:MAXSP_TABLE) = reshape([real :: &
         &-37.314,      0.0,     0.0, 0.01203,     0.0,     0.0,    0.0,&
         &-26.729,      0.0,     0.0, 0.01189,     0.0,     0.0,    0.0,&
         &-8.085,      0.0,     0.0, 0.01208,     0.0,     0.0,    0.0], shape(BFVEQS(1:7,41:MAXSP_TABLE)))

    !  COEFFICIENTS FOR BOARD FOOT VOLUME FOR TREES THAT ARE LARGER THAN
    !  THE TRANSITION SIZE

    BFVEQL(1:7,1:10) = reshape([real :: &
         &85.150,      0.0,     0.0, 0.00841,     0.0,     0.0,    0.0,&
         &-9.522,      0.0,     0.0, 0.01011,     0.0,     0.0,    0.0,&
         &10.603,      0.0,     0.0, 0.01218,     0.0,     0.0,    0.0,&
         &-50.680,      0.0,     0.0, 0.01306,     0.0,     0.0,    0.0,&
         &-4.064,      0.0,     0.0, 0.00799,     0.0,     0.0,    0.0,&
         &1.620,      0.0,     0.0, 0.01158,     0.0,     0.0,    0.0,&
         &124.425,      0.0,     0.0, 0.00694,     0.0,     0.0,    0.0,&
         &-298.784,      0.0,     0.0, 0.01595,     0.0,     0.0,    0.0,&
         &1.0,      1.0,     1.0,     1.0,     1.0,     1.0,    1.0,&
         &1.0,      1.0,     1.0,     1.0,     1.0,     1.0,    1.0], shape(BFVEQL(1:7,1:10)))
    BFVEQL(1:7,11:20) = reshape([real :: &
         &85.150,      0.0,     0.0, 0.00841,     0.0,     0.0,    0.0,&
         &1.0,      1.0,     1.0,     1.0,     1.0,     1.0,    1.0,&
         &10.603,      0.0,     0.0, 0.01218,     0.0,     0.0,    0.0,&
         &1.0,      1.0,     1.0,     1.0,     1.0,     1.0,    1.0,&
         &1.0,      1.0,     1.0,     1.0,     1.0,     1.0,    1.0,&
         &1.0,      1.0,     1.0,     1.0,     1.0,     1.0,    1.0,&
         &1.0,      1.0,     1.0,     1.0,     1.0,     1.0,    1.0,&
         &-298.784,      0.0,     0.0, 0.01595,     0.0,     0.0,    0.0,&
         &1.0,      1.0,     1.0,     1.0,     1.0,     1.0,    1.0,&
         &1.0,      1.0,     1.0,     1.0,     1.0,     1.0,    1.0], shape(BFVEQL(1:7,11:20)))
    BFVEQL(1:7,21:30) = reshape([real :: &
         &0.0,      0.0,     0.0,     0.0,     0.0,     0.0,    0.0,&
         &-9.522,      0.0,     0.0, 0.01011,     0.0,     0.0,    0.0,&
         &-50.680,      0.0,     0.0, 0.01306,     0.0,     0.0,    0.0,&
         &85.150,      0.0,     0.0, 0.00841,     0.0,     0.0,    0.0,&
         &1.0,      1.0,     1.0,     1.0,     1.0,     1.0,    1.0,&
         &1.0,      1.0,     1.0,     1.0,     1.0,     1.0,    1.0,&
         &1.0,      1.0,     1.0,     1.0,     1.0,     1.0,    1.0,&
         &14.111,      0.0,     0.0, 0.01103,     0.0,     0.0,    0.0,&
         &14.111,      0.0,     0.0, 0.01103,     0.0,     0.0,    0.0,&
         &14.111,      0.0,     0.0, 0.01103,     0.0,     0.0,    0.0], shape(BFVEQL(1:7,21:30)))
    BFVEQL(1:7,31:40) = reshape([real :: &
         &14.111,      0.0,     0.0, 0.01103,     0.0,     0.0,    0.0,&
         &14.111,      0.0,     0.0, 0.01103,     0.0,     0.0,    0.0,&
         &14.111,      0.0,     0.0, 0.01103,     0.0,     0.0,    0.0,&
         &-50.680,      0.0,     0.0, 0.01306,     0.0,     0.0,    0.0,&
         &-50.680,      0.0,     0.0, 0.01306,     0.0,     0.0,    0.0,&
         &-50.680,      0.0,     0.0, 0.01306,     0.0,     0.0,    0.0,&
         &-50.680,      0.0,     0.0, 0.01306,     0.0,     0.0,    0.0,&
         &-50.680,      0.0,     0.0, 0.01306,     0.0,     0.0,    0.0,&
         &-50.680,      0.0,     0.0, 0.01306,     0.0,     0.0,    0.0,&
         &14.111,      0.0,     0.0, 0.01103,     0.0,     0.0,    0.0], shape(BFVEQL(1:7,31:40)))
    BFVEQL(1:7,41:MAXSP_TABLE) = reshape([real :: &
         &-50.680,      0.0,     0.0, 0.01306,     0.0,     0.0,    0.0,&
         &-32.516,      0.0,     0.0, 0.01181,     0.0,     0.0,    0.0,&
         &14.111,      0.0,     0.0, 0.01103,     0.0,     0.0,    0.0], shape(BFVEQL(1:7,41:MAXSP_TABLE)))

    !  FLAG IDENTIFYING THE SIZE TRANSITION VARIABLE; 0=D, 1=D2H

    IBTRAN(1:MAXSP_TABLE) = [integer :: &
         &0, 0, 0, 0, 0, 0, 0, 0, 0, 0,&
         &0, 0, 0, 0, 0, 0, 0, 0, 0, 0,&
         &0, 0, 0, 0, 0, 0, 0, 0, 0, 0,&
         &0, 0, 0, 0, 0, 0, 0, 0, 0, 0,&
         &0, 0, 0]

    !  TRANSITION SIZE.  TREES OF LARGER SIZE (D OR D2H) WILL USE COEFFICIENTS
    !  FOR LARGER SIZE TREES.

    BTRAN(1:MAXSP_TABLE) = [real :: &
         &20.5,     20.5,    20.5,    20.5,    20.5,&
         &20.5,     20.5,    20.5,    20.5,    20.5,&
         &20.5,     20.5,    20.5,    20.5,    20.5,&
         &20.5,     20.5,    20.5,    20.5,    20.5,&
         &0.0,     20.5,    20.5,    20.5,    20.5,&
         &20.5,     20.5,    20.5,    20.5,    20.5,&
         &20.5,     20.5,    20.5,    20.5,    20.5,&
         &20.5,     20.5,    20.5,    20.5,    20.5,&
         &20.5,     20.5,    20.5]
  end subroutine CUBRDS_WS

end module CUBRDS_WS_MOD
