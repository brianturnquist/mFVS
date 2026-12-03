!================================================!
!   Initialize model coefficients and defaults   !
!================================================!
! IE $Id$
subroutine BLKDAT_IE
  use NATIVE_EXTENTS_MOD, only: MAXSP_TABLE => MAXSP_IE, &
       &NSPSPE_TABLE => NSPSPE_IE, MXFRCDS_TABLE => MXFRCDS_IE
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

  BKRAT = 0.
  COR2 = 1.
  HCOR2 = 1.
  RCOR2 = 1.0
  TREFMT = '(I4,T1,I7,F6.0,I1,A3,F4.1,F3.1,2F3.0,F4.1,I1,3(I2,I2),2I1,I2,2I3,&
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

  XMIN(1:MAXSP_TABLE) = [real :: 1.0, 1.0, 1.0, 0.5, 0.5, 0.5, 1.0, 0.5, 0.5, 1.0, 0.5,&
       &1.0, 1.0, 0.5, 0.5, 0.5, 1.0, 6.0, 3.0, 6.0, 6.0, 3.0, 0.5]
  DBHMID = [real :: 1.0,3.0,5.0,7.0,9.0,12.0,16.0,20.0,24.0,28.0]
  ISPSPE(1:NSPSPE_TABLE) = [integer :: 17,18,19,20,21]
  BNORML = [real :: spread(1.0,1,3),1.046,1.093,1.139,1.186,1.232,&
       &1.278,1.325,1.371,1.418,1.464,1.510,1.557,1.603,1.649,1.696,&
       &1.742,1.789]
  HHTMAX(1:MAXSP_TABLE) = [real :: 23.0, 27.0, spread(21.0,1,2), 22.0, 20.0, 24.0, spread(18.0,1,2), 17.0, 22.0,&
       &spread(27.0,1,2), 18.0, spread(6.0,1,2), 27.0, spread(16.0,1,5), 22.0]
  IFORCD(1:MXFRCDS_TABLE) = [integer :: 103,104,105,106,621,110,113,114,116,117,&
       &118,109,111,112,412,402,108,102,115,  0]
  IFORST(1:MXFRCDS_TABLE) = [integer :: 3,  4,  5,  4,  7, 10,  4, 14, 16, 17,&
       &4,  9, 11, 12, 19, 20, 11,  9, 12,  4]

  !     OCURHT ZEROES OUT PROBABILITIES WHICH CANNOT OCCUR BY DEFINITION.
  !     DIMENSIONED AT (16,MAXSP) WHERE THE FIRST INDEX IS A HABITAT TYPE.
  !     FOR SPECIES EXPANSION, NONE OF THE ADDED SPECIES HAVE NATURAL REGEN.

  OCURHT(1:16,1:2) = reshape([real :: &
       &0.0,0.0,0.0,0.0,1.0,1.0,1.0,1.0,1.0,1.0,0.0,1.0,1.0,0.0,1.0,0.0,&
       &spread(1.0,1,13),0.0,1.0,0.0], shape(OCURHT(1:16,1:2)))
  OCURHT(1:16,3:4) = reshape([real :: &
       &spread(1.0,1,15), 0.0,&
       &0.0,0.0,0.0,0.0,1.0,1.0,1.0,1.0,1.0,1.0,1.0,1.0,1.0,1.0,1.0,0.0], shape(OCURHT(1:16,3:4)))
  OCURHT(1:16,5:6) = reshape([real :: &
       &spread(0.0,1,9),1.0,spread(0.0,1,6),&
       &0.0,0.0,0.0,0.0,0.0,0.0,0.0,0.0,1.0,1.0,0.0,0.0,0.0,0.0,0.0,0.0], shape(OCURHT(1:16,5:6)))
  OCURHT(1:16,7:8) = reshape([real :: &
       &spread(1.0,1,16),&
       &0.0,0.0,0.0,0.0,1.0,1.0,1.0,1.0,1.0,1.0,1.0,1.0,1.0,1.0,1.0,1.0], shape(OCURHT(1:16,7:8)))
  OCURHT(1:16,9:11) = reshape([real :: &
       &0.0,0.0,0.0,0.0,1.0,1.0,1.0,0.0,1.0,1.0,1.0,1.0,1.0,1.0,1.0,1.0,&
       &1.0,1.0,1.0,1.0,1.0,1.0,1.0,1.0,1.0,spread(0.0,1,7),&
       &spread(0.0,1,16)], shape(OCURHT(1:16,9:11)))
  OCURHT(1:16,12:14) = reshape([real :: &
       &spread(0.0,1,16),&
       &spread(0.0,1,16),&
       &spread(0.0,1,16)], shape(OCURHT(1:16,12:14)))
  OCURHT(1:16,15:17) = reshape([real :: &
       &spread(0.0,1,16),&
       &spread(0.0,1,16),&
       &spread(0.0,1,16)], shape(OCURHT(1:16,15:17)))
  OCURHT(1:16,18:20) = reshape([real :: &
       &spread(0.0,1,16),&
       &spread(0.0,1,16),&
       &spread(0.0,1,16)], shape(OCURHT(1:16,18:20)))
  OCURHT(1:16,21:MAXSP_TABLE) = reshape([real :: &
       &spread(0.0,1,16),&
       &spread(0.0,1,16),&
       &spread(0.0,1,16)], shape(OCURHT(1:16,21:MAXSP_TABLE)))

  !     OCURNF ZEROES OUT PROBABILITIES ON NATIONAL FORESTS BY SPECIES.

  OCURNF(1:20,1:2) = reshape([real :: &
       &0.,0.,0.,1.,1.,0.,1.,0.,0.,1.,spread(0.0,1,3),1.,0.,1.,0.,0.,0.,0.,&
       &0.,0.,spread(1.0,1,3),0.,1.,0.,1.,1.,spread(0.0,1,3),1.,0.,1.,1.,0.,1.,0.], shape(OCURNF(1:20,1:2)))
  OCURNF(1:20,3:4) = reshape([real :: &
       &0.,0.,spread(1.0,1,3),0.,1.,0.,spread(1.0,1,4),0.,1.,0.,1.,1.,0.,1.,1.,&
       &0.,0.,spread(1.0,1,3),0.,1.,0.,0.,1.,spread(0.0,1,3),1.,0.,1.,1.,0.,1.,1.], shape(OCURNF(1:20,3:4)))
  OCURNF(1:20,5:6) = reshape([real :: &
       &spread(0.0,1,3),1.,1.,0.,1.,spread(0.0,1,6),1.,0.,1.,spread(0.0,1,4),&
       &spread(0.0,1,3),1.,1.,0.,1.,spread(0.0,1,6),1.,0.,1.,1.,spread(0.0,1,3)], shape(OCURNF(1:20,5:6)))
  OCURNF(1:20,7:8) = reshape([real :: &
       &0.,0.,spread(1.0,1,3),0.,1.,0.,spread(1.0,1,4),0.,1.,0.,1.,1.,0.,1.,1.,&
       &0.,0.,spread(1.0,1,3),0.,1.,0.,spread(1.0,1,4),0.,1.,0.,1.,1.,0.,1.,1.], shape(OCURNF(1:20,7:8)))
  OCURNF(1:20,9:11) = reshape([real :: &
       &0.,0.,spread(1.0,1,3),0.,1.,0.,spread(1.0,1,4),0.,1.,0.,1.,1.,0.,1.,1.,&
       &0.,0.,spread(1.0,1,3),0.,1.,0.,1.,spread(0.0,1,4),1.,0.,1.,1.,0.,1.,1.,&
       &spread(0.0,1,20)], shape(OCURNF(1:20,9:11)))
  OCURNF(1:20,12:MAXSP_TABLE) = reshape([real :: &
       &spread(0.0,1,20),&
       &spread(0.0,1,20),&
       &spread(0.0,1,20),&
       &spread(0.0,1,20),&
       &spread(0.0,1,20),&
       &spread(0.0,1,20),&
       &spread(0.0,1,20),&
       &spread(0.0,1,20),&
       &spread(0.0,1,20),&
       &spread(0.0,1,20),&
       &spread(0.0,1,20),&
       &spread(0.0,1,20)], shape(OCURNF(1:20,12:MAXSP_TABLE)))

  !     COMMON STATEMENT FOR PLOT VARIABLES.

  !     SPECIES LIST FOR INLAND EMPIRE VARIANT.

  !     1 = WESTERN WHITE PINE (WP)        PINUS MONTICOLA (FR0M NI)
  !     2 = WESTERN LARCH (WL)             LARIX OCCIDENTALIS (FR0M NI)
  !     3 = DOUGLAS-FIR (DF)               PSEUDOTSUGA MENZIESII (FR0M NI)
  !     4 = GRAND FIR (GF)                 ABIES GRANDIS (FR0M NI)
  !     5 = WESTERN HEMLOCK (WH)           TSUGA HETEROPHYLLA (FR0M NI)
  !     6 = WESTERN REDCEDAR (RC)          THUJA PLICATA (FR0M NI)
  !     7 = LODGEPOLE PINE (LP)            PINUS CONTORTA (FR0M NI)
  !     8 = ENGLEMAN SPRUCE (ES)           PICEA ENGELMANNII (FR0M NI)
  !     9 = SUBALPINE FIR (AF)             ABIES LASIOCARPA (FR0M NI)
  !    10 = PONDEROSA PINE (PP)            PINUS PONDEROSA (FR0M NI)
  !    11 = MOUNTAIN HEMLOCK (MH)          TSUGA MERTENSIANA (OT FR0M NI)
  !    12 = WHITEBARK PINE (WB)            PINUS ALBICAULIS (WL FR0M NI)
  !    13 = LIMBER PINE (LM)               PINUS FLEXILIS (FR0M TT)
  !    14 = SUBALPINE LARCH (LL)           LARIX LYALLII (AF FR0M NI)
  !    15 = SINGLELEAF PINYON (PM)         PINUS MONOPHYLLA (FR0M UT)
  !    16 = ROCKY MOUNTAIN JUNIPER (RM)    JUNIPERUS SCOPULORUM (FR0M UT)
  !    17 = PACIFIC YEW (PY)               TAXUS BREVIFOLIA (LM FR0M TT)
  !    18 = QUAKING ASPEN (AS)             POPULUS TREMULOIDES (FR0M UT)
  !    19 = COTTONWOOD (CO)                POPULUS SPP. (OH FR0M CR)
  !    20 = MOUNTAIN MAPLE (MM)            ACER GLABRUM (AS FROM UT)
  !    21 = PAPER BIRCH (PB)               BETULA PAPYRIFERA (AS FROM UT)
  !    22 = OTHER HARDWOODS (OH)           (OH FR0M CR)
  !    23 = OTHER SOFTWOODS (OS)           (FR0M NI)

  JSP(1:MAXSP_TABLE) = [character(len=4) :: &
       &'WP ',   'WL ',   'DF ',   'GF ',   'WH ',   'RC ',   'LP ',&
       &'ES ',   'AF ',   'PP ',   'MH ',   'WB ',   'LM ',   'LL ',&
       &'PM ',   'RM ',   'PY ',   'AS ',   'CO ',   'MM ',   'PB ',&
       &'OH ',   'OS ']

  FIAJSP(1:MAXSP_TABLE) = [character(len=4) :: &
       &'119',   '073',   '202',   '017',   '263',   '242',   '108',&
       &'093',   '019',   '122',   '264',   '101',   '113',   '072',&
       &'133',   '066',   '231',   '746',   '740',   '321',   '375',&
       &'998',   '299']

  PLNJSP(1:MAXSP_TABLE) = [character(len=6) :: &
       &'PIMO3 ','LAOC  ','PSME  ','ABGR  ','TSHE  ','THPL  ','PICO  ',&
       &'PIEN  ','ABLA  ','PIPO  ','TSME  ','PIAL  ','PIFL2 ','LALY  ',&
       &'PIMO  ','JUSC2 ','TABR2 ','POTR5 ','POPUL ','ACGL  ','BEPA  ',&
       &'2TB   ','2TN   ']

  JTYPE = [integer :: 10,100,110,130,140,160,170,180,190,200,&
       &210,220,230,250,260,280,290,310,320,330,&
       &340,350,360,370,380,400,410,420,430,440,&
       &450,460,470,480,500,501,502,505,506,510,&
       &515,516,520,529,530,540,545,550,555,560,&
       &565,570,575,579,590,600,610,620,630,635,&
       &640,650,660,670,675,680,685,690,700,701,&
       &710,720,730,740,750,770,780,790,800,810,&
       &820,830,840,850,860,870,890,900,910,920,&
       &925,930,940,950,999,spread(0,1,27)]

  NSP(1:MAXSP_TABLE,:) = reshape([character(len=4) :: 'WP1','WL1','DF1','GF1','WH1','RC1','LP1','ES1','AF1',&
       &'PP1','MH1','WB1','LM1','LL1','PM1','RM1','PY1','AS1',&
       &'CO1','MM1','PB1','OH1','OS1',&
       &'WP2','WL2','DF2','GF2','WH2','RC2','LP2','ES2','AF2',&
       &'PP2','MH2','WB2','LM2','LL2','PM2','RM2','PY2','AS2',&
       &'CO2','MM2','PB2','OH2','OS2',&
       &'WP3','WL3','DF3','GF3','WH3','RC3','LP3','ES3','AF3',&
       &'PP3','MH3','WB3','LM3','LL3','PM3','RM3','PY3','AS3',&
       &'CO3','MM3','PB3','OH3','OS3'], shape(NSP(1:MAXSP_TABLE,:)))

  !   COMMON STATEMENT FOR COEFFS VARIABLES

  HT1(1:MAXSP_TABLE) = [real :: &
       &5.19988, 4.97407, 4.81519, 5.00233, 4.97331, 4.89564,&
       &4.62171, 4.92190, 4.76537, 4.92880, 4.77951, 4.97407,&
       &4.19200, 4.76537,     3.2,     3.2, 4.19200, 4.44210,&
       &4.44210, 4.44210, 4.44210, 4.44210, 4.77951]
  HT2(1:MAXSP_TABLE) = [real :: &
       &-9.26718,-6.78347,-7.29306,-8.19365,-8.19730,-8.39057,&
       &-5.32481,-8.30289,-7.61062,-9.32795,-9.31743,-6.78347,&
       &-5.16510,-7.61062,    -5.0,    -5.0,-5.16510,-6.54050,&
       &-6.54050,-6.54050,-6.54050,-6.54050,-9.31743]

  !  RESIDUAL ERROR ESTIMATES WERE MULTIPLIED BY 0.75 TO APPROXIMATE
  !  CORRECTION FOR MEASUREMENT ERROR; 5/10/91--WRW.

  SIGMAR(1:MAXSP_TABLE) = [real :: &
       &0.3814,  0.4243,  0.4243,  0.4166,  0.4011,  0.4125,&
       &0.3606,  0.4121,  0.4345,  0.4243,  0.3433,  0.4243,&
       &0.4671,  0.4345,  0.2000,  0.2000,  0.4671,  0.3750,&
       &0.2000,  0.3750,  0.3750,  0.2000,  0.3433]

  REGNBK = 2.999

  S0 = 55329D0
  SS = 55329.

  LSCRN = .false.
  JOSCRN = 6

  JOSUME = 13

  KOLIST = 27
  FSTOPEN = .false.

end subroutine BLKDAT_IE


!     SP07: RUN THIS VARIANT'S FORMER BLOCK DATA INITIALIZERS ONCE PER PROCESS.
!     THE CONSTRUCTOR IN BASE/BLKINIT.C CALLS THIS WHEN THE PROGRAM OR SHARED
!     LIBRARY IS LOADED, WHICH IS WHEN THE BLOCK DATA VALUES USED TO TAKE
!     EFFECT. NOTHING RESETS THEM PER STAND: SOME ARE CHANGED DURING A RUN
!     AND KEEP THEIR NEW VALUES, AS BEFORE.
!
!     EACH VARIANT DEFINES BLKINIT IN ITS OWN BLKDAT FILE WHILE THE 24
!     PROGRAMS ARE BUILT SEPARATELY. THE INITIALIZERS WRITE DISJOINT
!     STORAGE, AS THE BLOCK DATA UNITS DID, SO THEIR ORDER DOES NOT MATTER.
!
!     BINDIMPL_IE RUNS FIRST: IT BINDS THE VARIANT'S EQUATION AND FIRE
!     IMPLEMENTATIONS TO THEIR DISPATCHERS (MOD12 + SP10, SP11 + MOD14).
!
!     FMBIOGRP_IE SETS THE NATIVE JENKINS BIOMASS GROUPS THAT FMCBLK_BASE
!     TOOK FROM A MANIFEST-SELECTED INCLUDE UNTIL SP11 + MOD14.

subroutine BLKINIT() bind(C, name='fvsBlockDataInit')
  use BINDIMPL_IE_MOD, only: BINDIMPL_IE
  use CUBRDS_IE_MOD, only: CUBRDS_IE
  use FMCBLK_BASE_MOD, only: FMCBLK_BASE
  use FMBIOGRP_IE_MOD, only: FMBIOGRP_IE
  use RDBLK1IE_MOD, only: RDBLK1_IE
  use ESBLKD_ESTB_MOD, only: ESBLKD_ESTB
  implicit none

  ! Check the native initializer without changing its external linkage.
  interface
    subroutine BLKDAT_IE()
    end subroutine BLKDAT_IE
  end interface

  logical, save :: LDONE = .false.

  if (LDONE) return
  LDONE = .true.
  call BINDIMPL_IE
  call BLKDAT_IE
  call CUBRDS_IE
  call FMCBLK_BASE
  call FMBIOGRP_IE
  call RDBLK1_IE
  call ESBLKD_ESTB
end subroutine BLKINIT