!================================================!
!   Initialize model coefficients and defaults   !
!================================================!
! CANADA-BC $Id$
subroutine BLKDAT_BC
  use NATIVE_EXTENTS_MOD, only: MAXSP_TABLE => MAXSP_BC, &
       &NSPSPE_TABLE => NSPSPE_BC, MXFRCDS_TABLE => MXFRCDS_BC
  !  FORMERLY BLOCK DATA BLKDAT (SP07): ITS DATA STATEMENTS ARE NOW
  !  ASSIGNMENTS, RUN ONCE PER PROCESS BY THE VARIANT'S BLKINIT.
  implicit none

  !     SEE **MAIN** FOR DICTIONARY OF VARIABLE NAMES.

  ! Common blocks
  include 'PRGPRM.f90'
  include 'COEFFS.f90'
  include 'ESCOMN.f90'
  include 'PDEN.f90'
  include 'ECON.f90'
  include 'HTCAL.f90'
  include 'CONTRL.f90'
  include 'PLOT.f90'
  include 'RANCOM.f90'
  include 'SCREEN.f90'
  include 'FVSSTDCM.f90'
  include 'BCPLOT.f90'
  include 'METRIC.f90'

  !  INITIALIZE THE HEIGHT ARCHIVE FLAG ONCE FOR BC. A DATA STATEMENT IN
  !  GRINIT_BC WOULD INITIALIZE THIS COMMON FLAG IN EVERY SP14 BINARY.
  LV2HTCP = .true.

  !     birch,aspen,cottonwood - from B. Snowdon: LS uses 0.94, 0.92, 0.93

  BKRAT = 0.
  COR2 = 1.
  HCOR2 = 1.
  RCOR2 = 1.0

  TREFMT = '(I4,T1,I7,F6.0,I1,A3,F5.1,F4.1,2F5.1,F5.1,I1,3(I2,I2),2I1,I2,2I3,&
       &2I1,F3.0)'

  YR = 10.0
  IRECNT = 0
  ICCODE = 0

  IREAD = 15
  ISTDAT = 2
  JOLIST = 3
  JOSTND = 16
  JOSUM = 4
  JOTREE = 8

  !   COMMON STATEMENT FOR ESCOMN VARIABLE

  XMIN(1:MAXSP_TABLE) = [real :: 1.0, 1.0, 1.0, 0.5, 0.5, 0.5, 1.0, 0.5, 0.5, 1.0,&
       &1.0, 1.0, 1.0, 1.0, 1.0]
  DBHMID = [real :: 1.0,3.0,5.0,7.0,9.0,12.0,16.0,20.0,24.0,28.0]
  ISPSPE(1:NSPSPE_TABLE) = [integer :: 11, 12, 13, 15]
  BNORML = [real :: spread(1.0,1,3),1.046,1.093,1.139,1.186,1.232,&
       &1.278,1.325,1.371,1.418,1.464,1.510,1.557,1.603,1.649,1.696,&
       &1.742,1.789]
  HHTMAX(1:MAXSP_TABLE) = [real :: 23.0,27.0,spread(21.0,1,2),22.0,20.0,24.0,spread(18.0,1,2),17.0,spread(20.0,1,3),&
       &21.0,20.0]
  IFORCD(1:MXFRCDS_TABLE) = 0
  IFORST(1:MXFRCDS_TABLE) = 0

  !     &  IFORCD /103,104,105,106,621,110,113,114,116,117,
  !     &         118,109,111,112,412,402,  0,  0,  0,  0/,
  !     &  IFORST / 3,  4,  5,  4,  7, 10,  4, 14, 16, 17,
  !     &           4,  9, 11, 12, 19, 20,  4,  4,  4,  4/

  !     OCURHT ZEROES OUT PROBABILITIES WHICH CANNOT OCCUR BY DEFINITION.
  !     OCURNF ZEROES OUT PROBABILITIES ON NATIONAL FORESTS BY SPECIES.
  !     - SET to 0; NOT USED IN STRP VERSION

  OCURHT(1:16,1:MAXSP_TABLE) = 0.0
  OCURNF(1:20,1:MAXSP_TABLE) = 0.0

  !     COMMON STATEMENT FOR PLOT VARIABLES.

  JSP(1:MAXSP_TABLE) = [character(len=4) :: 'PW ','LW ','FD ','BG ','HW ','CW ','PL ','SE ',&
       &'BL ','PY ','EP ','AT ','AC ','OC ','OH ']

  FIAJSP(1:MAXSP_TABLE) = [character(len=4) :: &
       &'119',   '073',   '202',   '017',   '263',   '242',   '108',&
       &'093',   '019',   '122',   '375',   '746',   '747',   '202',&
       &'376']

  PLNJSP(1:MAXSP_TABLE) = [character(len=6) :: &
       &'PIMO3 ','LAOC  ','PSME  ','ABGR  ','TSHE  ','THPL  ','PICO  ',&
       &'PIEN  ','ABLA  ','PIPO  ','BEPA  ','POTR5 ','POBAT ','SOFT  ',&
       &'HARD  ']

  !     JTYPE NOT USED IN BC VARIANT

  JTYPE = 0

  NSP(1:MAXSP_TABLE,:) = reshape([character(len=4) :: 'PW1','LW1','FD1','BG1','HW1','CW1','PL1','SE1','BL1',&
       &'PY1','EP1','AT1','AC1','OC1','OH1','PW2','LW2','FD2','BG2',&
       &'HW2','CW2','PL2','SE2','BL2','PY2','EP2','AT2','AC2','OC2',&
       &'OH2','PW3','LW3','FD3','BG3','HW3','CW3','PL3','SE3','BL3',&
       &'PY3','EP3','AT3','AC3','OC3','OH3'], shape(NSP(1:MAXSP_TABLE,:)))

  !     SPECIES LIST FOR BC VARIANT.

  !     1 = WESTERN WHITE PINE (WP)     [PW]
  !     2 = WESTERN LARCH (WL)          [LW]
  !     3 = DOUGLAS-FIR (DF)            [FD]
  !     4 = GRAND FIR (GF)              [BG]
  !     5 = WESTERN HEMLOCK (WH)        [HW]
  !     6 = WESTERN REDCEDAR (RC)       [CW]
  !     7 = LODGEPOLE PINE (LP)         [PL]
  !     8 = ENGELMANN SPRUCE (ES)       [SE] ! aka SX
  !     9 = SUBALPINE FIR (AF)          [BL]
  !    10 = PONDEROSA PINE (PP)         [PY]
  !    11 = BIRCH (PB)                  [EP] 24 in WC
  !    12 = ASPEN (AS)                  [AT] 26 in WC
  !    13 = COTTONWOOD (CW)             [AC] 27 in WC
  !    14 = OTHER CONIFER (OC)          [  ] ! FD
  !    15 = OTHER HARDWOOD (OH)         [  ] ! EP

  !   COMMON STATEMENT FOR COEFFS VARIABLES

  !     HT FOR EP,AT,AC TAKEN FROM WC-VARIANT

  HT1(1:MAXSP_TABLE) = [real :: &
       &5.19988, 4.97407, 4.81519, 5.00233, 4.97331, 4.89564,&
       &4.62171, 4.92190, 4.76537, 4.92880, 5.152,   5.152,&
       &5.152,   4.81519, 5.152]
  HT2(1:MAXSP_TABLE) = [real :: &
       &-9.26718,-6.78347,-7.29306,-8.19365,-8.19730,-8.39057,&
       &-5.32481,-8.30289,-7.61062,-9.32795,-13.576, -13.576,&
       &-13.576, -7.29306,-13.576]

  !     BEC-SPECIFIC RESIDUAL ERROR ESTIMATES ARE PROVIDED
  !     IN **DGF**

  ! divide by two here, rather than in DGF; otherwise sequential
  ! runs break down
  !      DATA SIGMAR/
  !    &   0.3814,  0.4243,  0.4243,  0.4166,  0.4011,  0.4125,
  !    &   0.3606,  0.4121,  0.4345,  0.4243,  0.5357,  0.5357,
  !    &   0.5357,  0.4243,  0.5357 /
  SIGMAR(1:MAXSP_TABLE) = [real :: &
       &0.1907,  0.2122,  0.2122,  0.2083,  0.2006,  0.2063,&
       &0.1803,  0.2061,  0.2173,  0.2122,  0.2679,  0.2679,&
       &0.2679,  0.2122,  0.2679]

  REGNBK = 2.999

  S0 = 55329D0
  SS = 55329.

  LSCRN = .false.
  JOSCRN = 6

  JOSUME = 13

  KOLIST = 27
  FSTOPEN = .false.

end subroutine BLKDAT_BC


!     SP07: RUN THIS VARIANT'S FORMER BLOCK DATA INITIALIZERS ONCE PER PROCESS.
!     THE CONSTRUCTOR IN BASE/BLKINIT.C CALLS THIS WHEN THE PROGRAM OR SHARED
!     LIBRARY IS LOADED, WHICH IS WHEN THE BLOCK DATA VALUES USED TO TAKE
!     EFFECT. NOTHING RESETS THEM PER STAND: SOME ARE CHANGED DURING A RUN
!     AND KEEP THEIR NEW VALUES, AS BEFORE.
!
!     EACH VARIANT KEEPS ITS OWN INITIALIZER. THE COMMON BLKINIT
!     CALLS ONLY THE INITIALIZER FOR THE SELECTED NATIVE DEFAULT.
!     THE FORMER BLOCK DATA ROUTINES KEEP THEIR NATIVE CALL ORDER.
!
!     BINDIMPL_BC RUNS FIRST: IT BINDS THE VARIANT'S EQUATION AND FIRE
!     IMPLEMENTATIONS TO THEIR DISPATCHERS (MOD12 + SP10, SP11 + MOD14).
!
!     FMBIOGRP_BC SETS THE NATIVE JENKINS BIOMASS GROUPS THAT FMCBLK_BASE
!     TOOK FROM A MANIFEST-SELECTED INCLUDE UNTIL SP11 + MOD14.

subroutine BLKINIT_BC()
  use BINDIMPL_BC_MOD, only: BINDIMPL_BC
  use FMCBLK_BASE_MOD, only: FMCBLK_BASE
  use FMBIOGRP_BC_MOD, only: FMBIOGRP_BC
  use RDBLK1BC_MOD, only: RDBLK1_BC
  use ESBLKD_STRP_MOD, only: ESBLKD_STRP
  implicit none

  ! Check the native initializer without changing its external linkage.
  interface
    subroutine BLKDAT_BC()
    end subroutine BLKDAT_BC
  end interface

  logical, save :: LDONE = .false.

  if (LDONE) return
  LDONE = .true.
  call BINDIMPL_BC
  call BLKDAT_BC
  call FMCBLK_BASE
  call FMBIOGRP_BC
  call RDBLK1_BC
  call ESBLKD_STRP
end subroutine BLKINIT_BC
