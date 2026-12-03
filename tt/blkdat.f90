!================================================!
!   Initialize model coefficients and defaults   !
!================================================!
! TT $Id$
subroutine BLKDAT_TT
  use NATIVE_EXTENTS_MOD, only: MAXSP_TABLE => MAXSP_TT, &
       &NSPSPE_TABLE => NSPSPE_TT, MXFRCDS_TABLE => MXFRCDS_TT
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
  include 'VARCOM.f90'
  include 'GGCOM.f90'
  include 'FVSSTDCM.f90'

  ! SPECIES ORDER FOR TETONS VARIANT:

  !  1=WB,  2=LM,  3=DF,  4=PM,  5=BS,  6=AS,  7=LP,  8=ES,  9=AF, 10=PP,
  ! 11=UJ, 12=RM, 13=BI, 14=MM, 15=NC, 16=MC, 17=OS, 18=OH

  ! VARIANT EXPANSION:
  ! BS USES ES EQUATIONS FROM TT
  ! PM USES PI (COMMON PINYON) EQUATIONS FROM UT
  ! PP USES PP EQUATIONS FROM CI
  ! UJ AND RM USE WJ (WESTERN JUNIPER) EQUATIONS FROM UT
  ! BI USES BM (BIGLEAF MAPLE) EQUATIONS FROM SO
  ! MM USES MM EQUATIONS FROM IE
  ! NC AND OH USE NC (NARROWLEAF COTTONWOOD) EQUATIONS FROM CR
  ! MC USES MC (CURL-LEAF MTN MAHOGANY) EQUATIONS FROM SO
  ! OS USES OT (OTHER SP.) EQUATIONS FROM TT

  !  1 = WHITEBARK PINE              WB   PINUS ALBICAULIS
  !  2 = LIMBER PINE                 LM   PINUS FLEXILIS
  !  3 = DOUGLAS-FIR                 DF   PSEUDOTSUGA MENZIESII
  !  4 = SINGLELEAF PINYON           PM   PINUS MONOPHYLLA
  !  5 = BLUE SPRUCE                 BS   PICEA PUNGENS
  !  6 = QUAKING ASPEN               AS   POPULUS TREMULOIDES
  !  7 = LODGEPOLE PINE              LP   PINUS CONTORTA
  !  8 = ENGELMANN SPRUCE            ES   PICEA ENGELMANNII
  !  9 = SUBALPINE FIR               AF   ABIES LASIOCARPA
  ! 10 = PONDEROSA PINE              PP   PINUS PONDEROSA
  ! 11 = UTAH JUNIPER                UJ   JUNIPERUS OSTEOSPERMA
  ! 12 = ROCKY MOUNTAIN JUNIPER      RM   JUNIPERUS SCOPULORUM
  ! 13 = BIGTOOTH MAPLE              BI   ACER GRANDIDENTATUM
  ! 14 = ROCKY MOUNTAIN MAPLE        MM   ACER GLABRUM
  ! 15 = NARROWLEAF COTTONWOOD       NC   POPULUS ANGUSTIFOLIA
  ! 16 = CURL-LEAF MOUNTAIN MAHOGANY MC   CERCOCARPUS LEDIFOLIUS
  ! 17 = OTHER SOFTWOOD              OS
  ! 18 = OTHER HARDWOOD              OH

  BKRAT = 0.

  !     TYPE DECLARATIONS AND COMMON STATEMENT FOR CONTROL VARIABLES.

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

  ! COMMON STATEMENT FOR ESCOMN VARIABLE.

  XMIN(1:MAXSP_TABLE) = [real :: &
       &1.0, 1.0, 1.0, 0.5, 0.5, 6.0, 1.0, 0.5, 0.5, 1.0,&
       &0.5, 0.5, 0.5, 6.0, 3.0, 0.5, 0.5, 3.0]
  DBHMID = [real :: 1.0,3.0,5.0,7.0,9.0,12.0,16.0,20.0,24.0,28.0]
  ISPSPE(1:NSPSPE_TABLE) = [integer :: 6,13,14,15]
  BNORML = [real :: spread(1.0,1,3),1.046,1.093,1.139,1.186,1.232,&
       &1.278,1.325,1.371,1.418,1.464,1.510,1.557,1.603,1.649,1.696,&
       &1.742,1.789]
  HHTMAX(1:MAXSP_TABLE) = [real :: &
       &23.0, 27.0, 21.0,  6.0, 18.0, 20.0, 24.0, 18.0, 18.0, 17.0,&
       &6.0,  6.0,  6.0, 16.0, 16.0,  6.0, 22.0, 16.0]
  IFORCD(1:MXFRCDS_TABLE) = [integer :: 103,104,105,106,621,110,113,114,116,117,&
       &118,109,111,112,412,402,108,102,115,  0]
  IFORST(1:MXFRCDS_TABLE) = [integer :: 3,  4,  5,  4,  7, 10,  4, 14, 16, 17,&
       &4,  9, 11, 12, 19, 20, 11,  9, 12,  4]

  !     OCURHT ZEROES OUT PROBABILITIES WHICH CANNOT OCCUR BY DEFINITION.
  !     (DIMENSIONED (16,MAXSP) WITH THE 16 BEING THE HABITAT TYPE GROUP
  !      AS SHOWN IN TABLE 3, PG 6, GTR INT-279) WHICH DOES NOT PERTAIN
  !      TO THE TT VARIANT)

  OCURHT(1:16,1:MAXSP_TABLE) = 0.0

  !     OCURNF ZEROES OUT PROBABILITIES ON NATIONAL FORESTS BY SPECIES.
  !     (DIMENSIONED 20,MAXSP WITH THE 20 BEING 20 FOREST CODES SHOWN
  !      IN ARRAY IFORCD ABOVE AND MAPPED AS SHOWN IN ARRAY IFORST)

  OCURNF(1:20,1:MAXSP_TABLE) = 0.0

  ! COMMON STATEMENT FOR PLOT VARIABLES.

  JSP(1:MAXSP_TABLE) = [character(len=4) :: &
       &'WB ',   'LM ',   'DF ',   'PM ',   'BS ',&
       &'AS ',   'LP ',   'ES ',   'AF ',   'PP ',&
       &'UJ ',   'RM ',   'BI ',   'MM ',   'NC ',&
       &'MC ',   'OS ',   'OH ']

  FIAJSP(1:MAXSP_TABLE) = [character(len=4) :: &
       &'101',   '113',   '202',   '133',   '096',&
       &'746',   '108',   '093',   '019',   '122',&
       &'065',   '066',   '322',   '321',   '749',&
       &'475',   '299',   '998']

  PLNJSP(1:MAXSP_TABLE) = [character(len=6) :: &
       &'PIAL  ','PIFL2 ','PSME  ','PIMO  ','PIPU  ',&
       &'POTR5 ','PICO  ','PIEN  ','ABLA  ','PIPO  ',&
       &'JUOS  ','JUSC2 ','ACGR3 ','ACGL  ','POAN3 ',&
       &'CELE3 ','2TN   ','2TB   ']

  JTYPE = [integer :: 130,170,250,260,280,290,310,320,330,420,&
       &470,510,520,530,540,550,570,610,620,640,&
       &660,670,680,690,710,720,730,830,850,999,spread(0,1,92)]

  NSP(1:MAXSP_TABLE,:) = reshape([character(len=4) :: &
       &'WB1','LM1','DF1','PM1','BS1','AS1','LP1','ES1','AF1','PP1',&
       &'UJ1','RM1','BI1','MM1','NC1','MC1','OS1','OH1',&
       &'WB2','LM2','DF2','PM2','BS2','AS2','LP2','ES2','AF2','PP2',&
       &'UJ2','RM2','BI2','MM2','NC2','MC2','OS2','OH2',&
       &'WB3','LM3','DF3','PM3','BS3','AS3','LP3','ES3','AF3','PP3',&
       &'UJ3','RM3','BI3','MM3','NC3','MC3','OS3','OH3'], shape(NSP(1:MAXSP_TABLE,:)))

  ! COMMON STATEMENT FOR COEFFS VARIABLES

  HT1(1:MAXSP_TABLE) = [real :: &
       &4.1920,  4.1920,  4.5175,  3.2000,  4.5822,&
       &4.4625,  4.4625,  4.5822,  4.3603,   4.993,&
       &3.2000,  3.2000,  4.7000,  4.4421,  4.4421,&
       &5.1520,  4.1920,  4.4421]
  HT2(1:MAXSP_TABLE) = [real :: &
       &-5.1651, -5.1651, -6.5129, -5.0000, -6.4818,&
       &-5.2223, -5.2223, -6.4818, -5.2148, -12.430,&
       &-5.0000, -5.0000, -6.3260, -6.5405, -6.5405,&
       &-13.5760, -5.1651, -6.5405]

  !  RESIDUAL ERROR ESTIMATES WERE MULTIPLIED BY 0.75 TO APPROXIMATE
  !  CORRECTION FOR MEASUREMENT ERROR.

  SIGMAR(1:MAXSP_TABLE) = [real :: &
       &0.46710, 0.46710, 0.48664,     0.2, 0.47645,&
       &0.48657, 0.48657, 0.47645, 0.44065,   0.230,&
       &0.2,     0.2,  0.5107,  0.3750,     0.2,&
       &0.5357, 0.46710,      0.2]

  BREAK(1:MAXSP_TABLE) = [real :: &
       &3.,   3.,   3.,  99.,   3.,   3.,   3.,   3.,   3.,   3.,&
       &99.,  99.,  99.,   3.,   1.,  99.,   3.,  1.]

  ! DATA STATEMENTS FOR VARIABLES IN VARCOM COMMON BLOCK

  B0ACCF(1:MAXSP_TABLE) = [real :: &
       &1.17527,  1.17527, -4.35709,       0., -0.55052,&
       &0., -0.90086, -0.55052, -4.35709,       0.,&
       &0.,       0.,       0.,       0.,       0.,&
       &0.,  1.17527,       0.]
  B1ACCF(1:MAXSP_TABLE) = [real :: &
       &-0.42124, -0.42124,  0.67307,       0., -0.02858,&
       &0.,  0.16996, -0.02858,  0.67307,       0.,&
       &0.,       0.,       0.,       0.,       0.,&
       &0., -0.42124,       0.]
  B0BCCF(1:MAXSP_TABLE) = [real :: &
       &-2.56002, -2.56002, -2.49682,       0., -2.26007,&
       &0., -1.50963, -2.26007, -2.49682,       0.,&
       &0.,       0.,       0.,       0.,       0.,&
       &0., -2.56002,       0.]
  B1BCCF(1:MAXSP_TABLE) = [real :: &
       &-0.58642, -0.58642, -0.51938,       0., -0.67115,&
       &0., -0.61825, -0.67115, -0.51938,       0.,&
       &0.,       0.,       0.,       0.,       0.,&
       &0., -0.58642,       0.]
  B0ASTD(1:MAXSP_TABLE) = [real :: &
       &1.08720,  1.08720,  1.13785,       0.,  1.09730,&
       &0.,  1.00749,  1.09730,  1.13785,       0.,&
       &0.,       0.,       0.,       0.,       0.,&
       &0.,  1.08720,       0.]
  B1BSTD(1:MAXSP_TABLE) = [real :: &
       &-0.00230, -0.00230, -0.00185,       0., -0.00130,&
       &0., -0.00435, -0.00130, -0.00185,       0.,&
       &0.,       0.,       0.,       0.,       0.,&
       &0., -0.00230,       0.]

  REGNBK = 2.999

  S0 = 55329D0
  SS = 55329.

  LSCRN = .false.
  JOSCRN = 6

  JOSUME = 13

  KOLIST = 27
  FSTOPEN = .false.

end subroutine BLKDAT_TT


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
!     BINDIMPL_TT RUNS FIRST: IT BINDS THE VARIANT'S EQUATION AND FIRE
!     IMPLEMENTATIONS TO THEIR DISPATCHERS (MOD12 + SP10, SP11 + MOD14).

subroutine BLKINIT() bind(C, name='fvsBlockDataInit')
  use BINDIMPL_TT_MOD, only: BINDIMPL_TT
  use CUBRDS_TT_MOD, only: CUBRDS_TT
  use FMCBLK_TT_MOD, only: FMCBLK_TT
  use RDBLK1TT_MOD, only: RDBLK1_TT
  use ESBLKD_STRP_MOD, only: ESBLKD_STRP
  implicit none

  ! Check the native initializer without changing its external linkage.
  interface
    subroutine BLKDAT_TT()
    end subroutine BLKDAT_TT
  end interface

  logical, save :: LDONE = .false.

  if (LDONE) return
  LDONE = .true.
  call BINDIMPL_TT
  call BLKDAT_TT
  call CUBRDS_TT
  call FMCBLK_TT
  call RDBLK1_TT
  call ESBLKD_STRP
end subroutine BLKINIT