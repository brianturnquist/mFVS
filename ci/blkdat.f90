!================================================!
!   Initialize model coefficients and defaults   !
!================================================!
! CI $Id$
subroutine BLKDAT_CI
  use NATIVE_EXTENTS_MOD, only: MAXSP_TABLE => MAXSP_CI, &
       &NSPSPE_TABLE => NSPSPE_CI, MXFRCDS_TABLE => MXFRCDS_CI
  !  FORMERLY BLOCK DATA BLKDAT (SP07): ITS DATA STATEMENTS ARE NOW
  !  ASSIGNMENTS, RUN ONCE PER PROCESS BY THE VARIANT'S BLKINIT.
  implicit none

  !     SEE **MAIN** FOR DICTIONARY OF VARIABLE NAMES.

  ! Common blocks
  include 'PRGPRM.f90'
  include 'COEFFS.f90'
  include 'PDEN.f90'
  include 'ESCOMN.f90'
  include 'ECON.f90'
  include 'HTCAL.f90'
  include 'CONTRL.f90'
  include 'PLOT.f90'
  include 'RANCOM.f90'
  include 'SCREEN.f90'
  include 'CICOM.f90'
  include 'FVSSTDCM.f90'

  !     SPECIES LIST FOR CENTRAL IDAHO VARIANT.

  !     1 = WESTERN WHITE PINE (WP)          PINUS MONTICOLA
  !     2 = WESTERN LARCH (WL)               LARIX OCCIDENTALIS
  !     3 = DOUGLAS-FIR (DF)                 PSEUDOTSUGA MENZIESII
  !     4 = GRAND FIR (GF)                   ABIES GRANDIS
  !     5 = WESTERN HEMLOCK (WH)             TSUGA HETEROPHYLLA
  !     6 = WESTERN REDCEDAR (RC)            THUJA PLICATA
  !     7 = LODGEPOLE PINE (LP)              PINUS CONTORTA
  !     8 = ENGLEMANN SPRUCE (ES)            PICEA ENGELMANNII
  !     9 = SUBALPINE FIR (AF)               ABIES LASIOCARPA
  !    10 = PONDEROSA PINE (PP)              PINUS PONDEROSA
  !    11 = WHITEBARK PINE (WB)              PINUS ALBICAULIS
  !    12 = PACIFIC YEW (PY)                 TAXUS BREVIFOLIA
  !    13 = QUAKING ASPEN (AS)               POPULUS TREMULOIDES
  !    14 = WESTERN JUNIPER (WJ)             JUNIPERUS OCCIDENTALIS
  !    15 = CURL-LEAF MOUNTAIN MAHOGANY (MC) CERCOCARPUS LEDIFOLIUS
  !    16 = LIMBER PINE (LM)                 PINUS FLEXILIS
  !    17 = BLACK COTTONWOOD (CW)            POPULUS BALSAMIFERA
  !                                          VAR. TRICHOCARPA
  !    18 = OTHER SOFTWOOD (OS)
  !    19 = OTHER HARDWOOD (OH)

  !  SURROGATE EQUATION ASSIGNMENT:

  !  FROM THE IE VARIANT:
  !      USE 17(PY) FOR 12(PY)             (IE17 IS REALLY TT2=LM)
  !      USE 18(AS) FOR 13(AS)             (IE18 IS REALLY UT6=AS)
  !      USE 13(LM) FOR 11(WB) AND 16(LM)  (IE13 IS REALLY TT2=LM)
  !      USE 19(CO) FOR 17(CW) AND 19(OH)  (IE19 IS REALLY CR38=OH)

  !  FROM THE UT VARIANT:
  !      USE 12(WJ) FOR 14(WJ)
  !      USE 20(MC) FOR 15(MC)             (UT20 = SO30=MC, WHICH IS
  !                                                  REALLY WC39=OT)

  !     TYPE DECLARATIONS AND COMMON STATEMENT FOR CONTROL VARIABLES.

  BKRAT(1:MAXSP_TABLE) = [real :: &
       &0.0,   0.0,   0.0,   0.0,   0.0,&
       &0.0,   0.0,   0.0,   0.0,   0.0,&
       &0.0,   0.0,   0.0,   0.0,   0.0,&
       &0.0,   0.0,   0.0,   0.0]

  COR2 = 1.
  HCOR2 = 1.
  RCOR2 = 1.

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

  XMIN(1:MAXSP_TABLE) = [real :: &
       &1.0, 1.0, 1.0, 0.5, 0.5, 0.5, 1.0, 0.5, 0.5, 1.0,&
       &1.0, 1.0, 6.0, 0.5, 0.5, 1.0, 3.0, 0.5, 3.0]

  DBHMID = [real :: 1.0,3.0,5.0,7.0,9.0,12.0,16.0,20.0,24.0,28.0]

  ISPSPE(1:NSPSPE_TABLE) = [integer :: 12,13,17]

  BNORML = [real :: spread(1.0,1,3),1.046,1.093,1.139,1.186,1.232,1.278,1.325,&
       &1.371,1.418,1.464,1.510,1.557,1.603,1.649,1.696,1.742,1.789]

  HHTMAX(1:MAXSP_TABLE) = [real :: &
       &23.0, 27.0, 21.0, 21.0, 22.0, 20.0, 24.0, 18.0, 18.0, 17.0,&
       &27.0, 27.0, 16.0,  6.0,  6.0, 27.0, 16.0, 22.0, 16.0]

  IFORCD(1:MXFRCDS_TABLE) = [integer :: 103,104,105,106,621,110,113,114,116,117,&
       &118,109,111,112,412,402,108,102,115,  0]
  IFORST(1:MXFRCDS_TABLE) = [integer :: 3,  4,  5,  4,  7, 10,  4, 14, 16, 17,&
       &4,  9, 11, 12, 19, 20, 11,  9, 12,  4]

  !     OCURHT ZEROES OUT PROBABILITIES WHICH CANNOT OCCUR BY DEFINITION.
  !     DIMENSIONED AT (16,MAXSP) WHERE THE FIRST INDEX IS A HABITAT TYPE.

  OCURHT(1:16,1:10) = reshape([real :: &
       &0., 0., 0., 0., 1., 1., 1., 1., 1., 1., 0., 1., 1., 0., 1., 0.,&
       &1., 1., 1., 1., 1., 1., 1., 1., 1., 1., 1., 1., 1., 0., 1., 0.,&
       &1., 1., 1., 1., 1., 1., 1., 1., 1., 1., 1., 1., 1., 1., 1., 0.,&
       &0., 0., 0., 0., 1., 1., 1., 1., 1., 1., 1., 1., 1., 1., 1., 0.,&
       &0., 0., 0., 0., 0., 0., 0., 0., 0., 1., 0., 0., 0., 0., 0., 0.,&
       &0., 0., 0., 0., 0., 0., 0., 0., 1., 1., 0., 0., 0., 0., 0., 0.,&
       &1., 1., 1., 1., 1., 1., 1., 1., 1., 1., 1., 1., 1., 1., 1., 1.,&
       &0., 0., 0., 0., 1., 1., 1., 1., 1., 1., 1., 1., 1., 1., 1., 1.,&
       &0., 0., 0., 0., 1., 1., 1., 0., 1., 1., 1., 1., 1., 1., 1., 1.,&
       &1., 1., 1., 1., 1., 1., 1., 1., 1., 0., 0., 0., 0., 0., 0., 0.], shape(OCURHT(1:16,1:10)))
  OCURHT(1:16,11:MAXSP_TABLE) = reshape([real :: &
       &0., 0., 0., 0., 0., 0., 0., 0., 0., 0., 0., 0., 0., 0., 0., 0.,&
       &0., 0., 0., 0., 0., 0., 0., 0., 0., 0., 0., 0., 0., 0., 0., 0.,&
       &0., 0., 0., 0., 0., 0., 0., 0., 0., 0., 0., 0., 0., 0., 0., 0.,&
       &0., 0., 0., 0., 0., 0., 0., 0., 0., 0., 0., 0., 0., 0., 0., 0.,&
       &0., 0., 0., 0., 0., 0., 0., 0., 0., 0., 0., 0., 0., 0., 0., 0.,&
       &0., 0., 0., 0., 0., 0., 0., 0., 0., 0., 0., 0., 0., 0., 0., 0.,&
       &0., 0., 0., 0., 0., 0., 0., 0., 0., 0., 0., 0., 0., 0., 0., 0.,&
       &0., 0., 0., 0., 0., 0., 0., 0., 0., 0., 0., 0., 0., 0., 0., 0.,&
       &0., 0., 0., 0., 0., 0., 0., 0., 0., 0., 0., 0., 0., 0., 0., 0.], shape(OCURHT(1:16,11:MAXSP_TABLE)))

  !     OCURNF ZEROES OUT PROBABILITIES ON NATIONAL FORESTS BY SPECIES.
  !     DIMENSIONED AT (20,MAXSP) WHERE THE FIRST INDEX IS A NATIONAL FOREST.

  OCURNF(1:20,1:5) = reshape([real :: &
       &0., 0., 0., 1., 1., 0., 1., 0., 0., 1., 0., 0., 0., 1., 0.,&
       &1., 0., 0., 0., 0.,&
       &0., 0., 1., 1., 1., 0., 1., 0., 1., 1., 0., 0., 0., 1., 0.,&
       &1., 1., 0., 1., 1.,&
       &0., 0., 1., 1., 1., 0., 1., 0., 1., 1., 1., 1., 0., 1., 0.,&
       &1., 1., 0., 1., 1.,&
       &0., 0., 1., 1., 1., 0., 1., 0., 0., 1., 0., 0., 0., 1., 0.,&
       &1., 1., 0., 1., 1.,&
       &0., 0., 0., 1., 1., 0., 1., 0., 0., 0., 0., 0., 0., 1., 0.,&
       &1., 0., 0., 0., 0.], shape(OCURNF(1:20,1:5)))
  OCURNF(1:20,6:10) = reshape([real :: &
       &0., 0., 0., 1., 1., 0., 1., 0., 0., 0., 0., 0., 0., 1., 0.,&
       &1., 1., 0., 0., 0.,&
       &0., 0., 1., 1., 1., 0., 1., 0., 1., 1., 1., 1., 0., 1., 0.,&
       &1., 1., 0., 1., 1.,&
       &0., 0., 1., 1., 1., 0., 1., 0., 1., 1., 1., 1., 0., 1., 0.,&
       &1., 1., 0., 1., 1.,&
       &0., 0., 1., 1., 1., 0., 1., 0., 1., 1., 1., 1., 0., 1., 0.,&
       &1., 1., 0., 1., 1.,&
       &0., 0., 1., 1., 1., 0., 1., 0., 1., 0., 0., 0., 0., 1., 0.,&
       &1., 1., 0., 1., 1.], shape(OCURNF(1:20,6:10)))
  OCURNF(1:20,11:15) = reshape([real :: &
       &0., 0., 0., 0., 0., 0., 0., 0., 0., 0., 0., 0., 0., 0., 0.,&
       &0., 0., 0., 0., 0.,&
       &0., 0., 0., 0., 0., 0., 0., 0., 0., 0., 0., 0., 0., 0., 0.,&
       &0., 0., 0., 0., 0.,&
       &0., 0., 0., 0., 0., 0., 0., 0., 0., 0., 0., 0., 0., 0., 0.,&
       &0., 0., 0., 0., 0.,&
       &0., 0., 0., 0., 0., 0., 0., 0., 0., 0., 0., 0., 0., 0., 0.,&
       &0., 0., 0., 0., 0.,&
       &0., 0., 0., 0., 0., 0., 0., 0., 0., 0., 0., 0., 0., 0., 0.,&
       &0., 0., 0., 0., 0.], shape(OCURNF(1:20,11:15)))
  OCURNF(1:20,16:MAXSP_TABLE) = reshape([real :: &
       &0., 0., 0., 0., 0., 0., 0., 0., 0., 0., 0., 0., 0., 0., 0.,&
       &0., 0., 0., 0., 0.,&
       &0., 0., 0., 0., 0., 0., 0., 0., 0., 0., 0., 0., 0., 0., 0.,&
       &0., 0., 0., 0., 0.,&
       &0., 0., 0., 0., 0., 0., 0., 0., 0., 0., 0., 0., 0., 0., 0.,&
       &0., 0., 0., 0., 0.,&
       &0., 0., 0., 0., 0., 0., 0., 0., 0., 0., 0., 0., 0., 0., 0.,&
       &0., 0., 0., 0., 0.], shape(OCURNF(1:20,16:MAXSP_TABLE)))

  !     COMMON STATEMENT FOR PLOT VARIABLES.

  JSP(1:MAXSP_TABLE) = [character(len=4) :: &
       &'WP ',   'WL ',   'DF ',   'GF ',   'WH ',&
       &'RC ',   'LP ',   'ES ',   'AF ',   'PP ',&
       &'WB ',   'PY ',   'AS ',   'WJ ',   'MC ',&
       &'LM ',   'CW ',   'OS ',   'OH ']

  FIAJSP(1:MAXSP_TABLE) = [character(len=4) :: &
       &'119',   '073',   '202',   '017',   '263',&
       &'242',   '108',   '093',   '019',   '122',&
       &'101',   '231',   '746',   '064',   '475',&
       &'113',   '747',   '299',   '998']

  PLNJSP(1:MAXSP_TABLE) = [character(len=6) :: &
       &'PIMO3 ','LAOC  ','PSME  ','ABGR  ','TSHE  ',&
       &'THPL  ','PICO  ','PIEN  ','ABLA  ','PIPO  ',&
       &'PIAL  ','TABR2 ','POTR5 ','JUOC  ','CELE3 ',&
       &'PIFL2 ','POBAT ','2TN   ','2TB   ']

  JTYPE = [integer :: 130,170,250,260,280,290,310,320,330,420,&
       &470,510,520,530,540,550,570,610,620,640,&
       &660,670,680,690,710,720,730,830,850,999,spread(0,1,92)]

  NSP(1:MAXSP_TABLE,:) = reshape([character(len=4) :: &
       &'WP1','WL1','DF1','GF1','WH1','RC1','LP1','ES1','AF1','PP1',&
       &'WB1','PY1','AS1','WJ1','MC1','LM1','CW1','OS1','OH1',&
       &'WP2','WL2','DF2','GF2','WH2','RC2','LP2','ES2','AF2','PP2',&
       &'WB2','PY2','AS2','WJ2','MC2','LM2','CW2','OS2','OH2',&
       &'WP3','WL3','DF3','GF3','WH3','RC3','LP3','ES3','AF3','PP3',&
       &'WB3','PY3','AS3','WJ3','MC3','LM3','CW3','OS3','OH3'], shape(NSP(1:MAXSP_TABLE,:)))

  !      COMMON STATEMENT FOR CICOM VARIABLES.

  ICITYP = [integer :: &
       &50,  60,  70,  80, 100, 120, 130, 140, 160, 161,&
       &162, 170, 190, 195, 200, 210, 220, 221, 222, 250,&
       &260, 262, 264, 265, 280, 290, 310, 313, 315, 320,&
       &323, 324, 325, 330, 331, 332, 334, 340, 341, 343,&
       &344, 360, 370, 371, 372, 375, 380, 385, 390, 392,&
       &393, 395, 396, 397, 398, 400, 410, 440, 490, 493,&
       &500, 505, 510, 511, 515, 520, 525, 526, 527, 580,&
       &585, 590, 591, 592, 593, 600, 605, 620, 621, 625,&
       &635, 636, 637, 638, 640, 645, 650, 651, 652, 654,&
       &655, 660, 661, 662, 663, 670, 671, 672, 690, 691,&
       &692, 694, 700, 705, 720, 721, 723, 730, 731, 732,&
       &734, 740, 745, 750, 780, 790, 791, 793, 810, 830,&
       &831, 833, 850, 870, 900, 905, 920, 940, 955, 999]

  !   COMMON STATEMENT FOR COEFFS VARIABLES

  !   WP HT-DBH COEFFS FROM NI VARIANT, PP FROM BM VARIANT

  HT1(1:MAXSP_TABLE) = [real :: &
       &5.19988,   5.16306,   4.94866,   5.02706,   5.02706,&
       &5.16306,   4.80016,   5.09964,   4.91417,     4.993,&
       &4.19200,   4.19200,   4.44210,    3.2000,    5.1520,&
       &4.19200,   4.44210,   4.80016,   4.44210]
  HT2(1:MAXSP_TABLE) = [real :: &
       &-9.26718,  -9.25656,  -9.75378, -11.21681, -11.21681,&
       &-9.25656,  -6.51738, -10.79269,  -9.36400,   -12.430,&
       &-5.16510,  -5.16510,  -6.54050,   -5.0000,  -13.5760,&
       &-5.16510,  -6.54050,  -6.51738,  -6.54050]

  SIGMAR(1:MAXSP_TABLE) = [real :: &
       &0.230,     0.206,     0.267,     0.260,     0.260,&
       &0.206,     0.203,     0.232,     0.245,     0.230,&
       &0.4671,    0.4671,    0.3750,       0.2,    0.5357,&
       &0.4671,    0.2000,     0.203,    0.2000]

  REGNBK = 2.999

  S0 = 55329D0
  SS = 55329.

  LSCRN = .false.
  JOSCRN = 6

  JOSUME = 13

  KOLIST = 27
  FSTOPEN = .false.

end subroutine BLKDAT_CI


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
!     BINDIMPL_CI RUNS FIRST: IT BINDS THE VARIANT'S EQUATION AND FIRE
!     IMPLEMENTATIONS TO THEIR DISPATCHERS (MOD12 + SP10, SP11 + MOD14).

subroutine BLKINIT() bind(C, name='fvsBlockDataInit')
  use BINDIMPL_CI_MOD, only: BINDIMPL_CI
  use CUBRDS_CI_MOD, only: CUBRDS_CI
  use FMCBLK_CI_MOD, only: FMCBLK_CI
  use RDBLK1CI_MOD, only: RDBLK1_CI
  use ESBLKD_ESTB_MOD, only: ESBLKD_ESTB
  implicit none

  ! Check the native initializer without changing its external linkage.
  interface
    subroutine BLKDAT_CI()
    end subroutine BLKDAT_CI
  end interface

  logical, save :: LDONE = .false.

  if (LDONE) return
  LDONE = .true.
  call BINDIMPL_CI
  call BLKDAT_CI
  call CUBRDS_CI
  call FMCBLK_CI
  call RDBLK1_CI
  call ESBLKD_ESTB
end subroutine BLKINIT