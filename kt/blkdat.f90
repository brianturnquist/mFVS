!================================================!
!   Initialize model coefficients and defaults   !
!================================================!
! KT $Id$
subroutine BLKDAT_KT
  use NATIVE_EXTENTS_MOD, only: MAXSP_TABLE => MAXSP_KT, &
       &NSPSPE_TABLE => NSPSPE_KT, MXFRCDS_TABLE => MXFRCDS_KT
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
  include 'KOTCOM.f90'
  include 'FVSSTDCM.f90'

  KOTHAB = [integer :: 10,65,70,74,79,91,92,93,95,100,110,120,130,140,141,&
       &161,170,171,172,180,181,182,200,210,220,221,230,250,&
       &260,261,262,263,280,281,282,283,290,291,292,293,310,&
       &311,312,313,315,320,321,322,323,324,330,331,332,340,&
       &350,360,370,371,400,410,420,421,422,430,440,450,460,&
       &461,470,480,500,501,502,505,507,508,510,511,515,520,&
       &521,522,523,524,529,530,531,532,533,534,540,542,545,&
       &550,565,570,571,572,573,574,575,577,578,579,580,585,&
       &590,591,592,610,620,621,622,623,624,625,630,632,635,&
       &636,640,641,642,650,651,652,653,654,655,660,661,662,&
       &663,670,671,672,673,674,680,690,691,692,693,700,710,&
       &712,720,730,731,732,733,734,740,750,751,761,770,780,&
       &790,791,792,810,820,830,831,832,850,860,870,900,910,&
       &920,930,940,950]

  !  TYPE DECLARATIONS AND COMMON STATEMENT FOR CONTROL VARIABLES.

  BKRAT(1:MAXSP_TABLE) = [real :: 0.964,0.851,0.867,0.915,0.934,0.950,0.969,0.956,&
       &0.937,0.890,0.934]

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

  !  COMMON STATEMENT FOR ESCOMN VARIABLE

  XMIN(1:MAXSP_TABLE) = [real :: 1.0, 1.0, 1.0, 0.5, 0.5, 0.5, 1.0, 0.5, 0.5, 1.0, 0.5]
  DBHMID = [real :: 1.0,3.0,5.0,7.0,9.0,12.0,16.0,20.0,24.0,28.0]
  ISPSPE(1:NSPSPE_TABLE) = 12
  BNORML = [real :: spread(1.0,1,3),1.046,1.093,1.139,1.186,1.232,&
       &1.278,1.325,1.371,1.418,1.464,1.510,1.557,1.603,1.649,1.696,&
       &1.742,1.789]
  HHTMAX(1:MAXSP_TABLE) = [real :: 23.0,27.0,spread(21.0,1,2),22.0,20.0,24.0,&
       &spread(18.0,1,2),17.0,22.0]
  IFORCD(1:MXFRCDS_TABLE) = [integer :: 103,104,105,106,621,110,113,114,116,117,&
       &118,109,111,112,412,402,108,102,115,  0]
  IFORST(1:MXFRCDS_TABLE) = [integer :: 3,  4,  5,  4,  7, 10,  4, 14, 16, 17,&
       &4,  9, 11, 12, 19, 20, 11,  9, 12,  4]

  !     OCURHT ZEROES OUT PROBABILITIES WHICH CANNOT OCCUR BY DEFINITION.

  OCURHT(1:16,1:2) = reshape([real :: &
       &0.0,0.0,0.0,0.0,1.0,1.0,1.0,1.0,1.0,1.0,0.0,1.0,1.0,0.0,1.0,0.0,&
       &spread(1.0,1,13),                                             0.0,1.0,0.0], shape(OCURHT(1:16,1:2)))
  OCURHT(1:16,3:4) = reshape([real :: spread(1.0,1,15), 0.0,&
       &0.0,0.0,0.0,0.0,1.0,1.0,1.0,1.0,1.0,1.0,1.0,1.0,1.0,1.0,1.0,0.0], shape(OCURHT(1:16,3:4)))
  OCURHT(1:16,5:6) = reshape([real :: spread(0.0,1,9),1.0,spread(0.0,1,6),&
       &0.0,0.0,0.0,0.0,0.0,0.0,0.0,0.0,1.0,1.0,0.0,0.0,0.0,0.0,0.0,0.0], shape(OCURHT(1:16,5:6)))
  OCURHT(1:16,7:8) = reshape([real :: spread(1.0,1,16),&
       &0.0,0.0,0.0,0.0,1.0,1.0,1.0,1.0,1.0,1.0,1.0,1.0,1.0,1.0,1.0,1.0], shape(OCURHT(1:16,7:8)))
  OCURHT(1:16,9:11) = reshape([real :: &
       &0.0,0.0,0.0,0.0,1.0,1.0,1.0,0.0,1.0,1.0,1.0,1.0,1.0,1.0,1.0,1.0,&
       &1.0,1.0,1.0,1.0,1.0,1.0,1.0,1.0,1.0,spread(0.0,1,7),            spread(0.0,1,16)], shape(OCURHT(1:16,9:11)))

  !     OCURNF ZEROES OUT PROBABILITIES ON NATIONAL FORESTS BY SPECIES.

  OCURNF(1:20,1:2) = reshape([real :: &
       &0.,0.,0.,1.,1.,0.,1.,0.,0.,1.,spread(0.0,1,3),   1.,0.,1.,0.,0.,0.,0.,&
       &0.,0.,spread(1.0,1,3),   0.,1.,0.,1.,1.,spread(0.0,1,3),   1.,0.,1.,1.,0.,1.,0.], shape(OCURNF(1:20,1:2)))
  OCURNF(1:20,3:4) = reshape([real :: &
       &0.,0.,spread(1.0,1,3),   0.,1.,0.,spread(1.0,1,4),      0.,1.,0.,1.,1.,0.,1.,1.,&
       &0.,0.,spread(1.0,1,3),   0.,1.,0.,0.,1.,spread(0.0,1,3),   1.,0.,1.,1.,0.,1.,1.], shape(OCURNF(1:20,3:4)))
  OCURNF(1:20,5:6) = reshape([real :: &
       &spread(0.0,1,3),   1.,1.,0.,1.,spread(0.0,1,6),            1.,0.,1.,spread(0.0,1,4),&
       &spread(0.0,1,3),   1.,1.,0.,1.,spread(0.0,1,6),            1.,0.,1.,1.,spread(0.0,1,3)], shape(OCURNF(1:20,5:6)))
  OCURNF(1:20,7:8) = reshape([real :: &
       &0.,0.,spread(1.0,1,3),   0.,1.,0.,spread(1.0,1,4),      0.,1.,0.,1.,1.,0.,1.,1.,&
       &0.,0.,spread(1.0,1,3),   0.,1.,0.,spread(1.0,1,4),      0.,1.,0.,1.,1.,0.,1.,1.], shape(OCURNF(1:20,7:8)))
  OCURNF(1:20,9:11) = reshape([real :: &
       &0.,0.,spread(1.0,1,3),   0.,1.,0.,spread(1.0,1,4),      0.,1.,0.,1.,1.,0.,1.,1.,&
       &0.,0.,spread(1.0,1,3),0.,1.,0.,1.,spread(0.0,1,4),1.,0.,1.,1.,0.,1.,1.,  spread(0.0,1,20)], shape(OCURNF(1:20,9:11)))

  !  COMMON STATEMENT FOR PLOT VARIABLES.

  !     SPECIES LIST FOR KOOKANTL VARIANT.

  !     1 = WESTERN WHITE PINE (WP)        PINUS MONTICOLA
  !     2 = WESTERN LARCH (WL)             LARIX OCCIDENTALIS
  !     3 = DOUGLAS-FIR (DF)               PSEUDOTSUGA MENZIESII
  !     4 = GRAND FIR (GF)                 ABIES GRANDIS
  !     5 = WESTERN HEMLOCK (WH)           TSUGA HETEROPHYLLA
  !     6 = WESTERN REDCEDAR (RC)          THUJA PLICATA
  !     7 = LODGEPOLE PINE (LP)            PINUS CONTORTA
  !     8 = ENGLEMAN SPRUCE (ES)           PICEA ENGELMANNII
  !     9 = SUBALPINE FIR (AF)             ABIES LASIOCARPA
  !    10 = PONDEROSA PINE (PP)            PINUS PONDEROSA
  !    11 = OTHER (OT)  grown as MOUNTAIN HEMLOCK   TSUGA MERTENSIANA

  JSP(1:MAXSP_TABLE) = [character(len=4) :: &
       &'WP ',   'WL ',   'DF ',   'GF ',   'WH ',   'RC ',   'LP ',&
       &'ES ',   'AF ',   'PP ',   'OT ']

  FIAJSP(1:MAXSP_TABLE) = [character(len=4) :: &
       &'119',   '073',   '202',   '017',   '263',   '242',   '108',&
       &'093',   '019',   '122',   '999']

  PLNJSP(1:MAXSP_TABLE) = [character(len=6) :: &
       &'PIMO3 ','LAOC  ','PSME  ','ABGR  ','TSHE  ','THPL  ','PICO  ',&
       &'PIEN  ','ABLA  ','PIPO  ','2TREE ']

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
       &'PP1','OT1','WP2','WL2','DF2','GF2','WH2','RC2','LP2','ES2',&
       &'AF2','PP2','OT2',&
       &'WP3','WL3','DF3','GF3','WH3','RC3','LP3','ES3','AF3','PP3','OT3'&
       &], shape(NSP(1:MAXSP_TABLE,:)))

  !   COMMON STATEMENT FOR COEFFS VARIABLES

  HT1(1:MAXSP_TABLE) = [real :: &
       &5.186772,5.054504,4.876799,5.063864,4.927262,4.881348,&
       &4.777827,5.079578,4.930150,5.019903,4.77951]
  HT2(1:MAXSP_TABLE) = [real :: &
       &-10.421897,-8.618720,-9.146701,-9.892393,-8.727470,-9.628555,&
       &-6.336417,-10.201550,-8.825197,-12.014787,-9.31743]

  !  RESIDUAL ERROR ESTIMATES WERE MULTIPLIED BY 0.75 TO APPROXIMATE
  !  CORRECTION FOR MEASUREMENT ERROR; 5/10/91--WRW.

  SIGMAR(1:MAXSP_TABLE) = [real :: &
       &0.4099,  0.4263,  0.4149,  0.4069,  0.3989,  0.4003,&
       &0.3861,  0.4171,  0.4249,  0.3891,  0.3433]

  REGNBK = 2.999

  S0 = 55329D0
  SS = 55329.

  LSCRN = .false.
  JOSCRN = 6

  JOSUME = 13

  KOLIST = 27
  FSTOPEN = .false.

end subroutine BLKDAT_KT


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
!     BINDIMPL_KT RUNS FIRST: IT BINDS THE VARIANT'S EQUATION AND FIRE
!     IMPLEMENTATIONS TO THEIR DISPATCHERS (MOD12 + SP10, SP11 + MOD14).
!
!     FMBIOGRP_KT SETS THE NATIVE JENKINS BIOMASS GROUPS THAT FMCBLK_BASE
!     TOOK FROM A MANIFEST-SELECTED INCLUDE UNTIL SP11 + MOD14.

subroutine BLKINIT() bind(C, name='fvsBlockDataInit')
  use BINDIMPL_KT_MOD, only: BINDIMPL_KT
  use CUBRDS_KT_MOD, only: CUBRDS_KT
  use FMCBLK_BASE_MOD, only: FMCBLK_BASE
  use FMBIOGRP_KT_MOD, only: FMBIOGRP_KT
  use RDBLK1_MOD, only: RDBLK1_KT
  use ESBLKD_ESTB_MOD, only: ESBLKD_ESTB
  implicit none

  ! Check the native initializer without changing its external linkage.
  interface
    subroutine BLKDAT_KT()
    end subroutine BLKDAT_KT
  end interface

  logical, save :: LDONE = .false.

  if (LDONE) return
  LDONE = .true.
  call BINDIMPL_KT
  call BLKDAT_KT
  call CUBRDS_KT
  call FMCBLK_BASE
  call FMBIOGRP_KT
  call RDBLK1_KT
  call ESBLKD_ESTB
end subroutine BLKINIT