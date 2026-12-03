!================================================!
!   Initialize model coefficients and defaults   !
!================================================!
! UT $Id$
subroutine BLKDAT_UT
  use NATIVE_EXTENTS_MOD, only: MAXSP_TABLE => MAXSP_UT, &
       &NSPSPE_TABLE => NSPSPE_UT, MXFRCDS_TABLE => MXFRCDS_UT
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
  include 'GGCOM.f90'
  include 'FVSSTDCM.f90'

  ! SPECIES LIST FOR UTAH VARIANT:

  !  1=WB,  2=LM,  3=DF,  4=WF,  5=BS,  6=AS,  7=LP,  8=ES,  9=AF, 10=PP,
  ! 11=PI, 12=WJ, 13=GO, 14=PM, 15=RM, 16=UJ, 17=GB, 18=NC, 19=FC, 20=MC,
  ! 21=BI, 22=BE, 23=OS, 24=OH

  ! VARIANT EXPANSION:
  ! GO AND OH USE OA (OAK SP.) EQUATIONS FROM UT
  ! PM USES PI (COMMON PINYON) EQUATIONS FROM UT
  ! RM AND UJ USE WJ (WESTERN JUNIPER) EQUATIONS FROM UT
  ! GB USES BC (BRISTLECONE PINE) EQUATIONS FROM CR
  ! NC, FC, AND BE USE NC (NARROWLEAF COTTONWOOD) EQUATIONS FROM CR
  ! MC USES MC (CURL-LEAF MTN-MAHOGANY) EQUATIONS FROM SO
  ! BI USES BM (BIGLEAF MAPLE) EQUATIONS FROM SO
  ! OS USES OT (OTHER SP.) EQUATIONS FROM UT

  !     1 = WHITEBARK PINE               WB  PINUS ALBICAULIS
  !     2 = LIMBER PINE                  LM  PINUS FLEXILIS
  !     3 = DOUGLAS-FIR                  DF  PSEUDOTSUGA MENZIESII
  !     4 = WHITE FIR                    WF  ABIES CONCOLOR
  !     5 = BLUE SPRUCE                  BS  PICEA PUNGENS
  !     6 = QUAKING ASPEN                AS  POPULUS TREMULOIDES
  !     7 = LODGEPOLE PINE               LP  PINUS CONTORTA
  !     8 = ENGELMANN SPRUCE             ES  PICEA ENGELMANNII
  !     9 = SUBALPINE FIR                AF  ABIES LASIOCARPA
  !    10 = PONDEROSA PINE               PP  PINUS PONDEROSA
  !    11 = COMMON PINYON                PI  PINUS EDULIS
  !    12 = WESTERN JUNIPER              WJ  JUNIPERUS OCCIDENTALIS
  !    13 = GAMBEL OAK                   GO  QUERCUS GAMBELII
  !    14 = SINGLELEAF PINYON            PM  PINUS MONOPHYLLA
  !    15 = ROCKY MOUNTAIN JUNIPER       RM  JUNIPERUS SCOPULORUM
  !    16 = UTAH JUNIPER                 UJ  JUNIPERUS OSTEOSPERMA
  !    17 = GREAT BASIN BRISTLECONE PINE GB  PINUS LONGAEVA
  !    18 = NARROWLEAF COTTONWOOD        NC  POPULUS ANGUSTIFOLIA
  !    19 = FREMONT COTTONWOOD           FC  POPULUS FREMONTII
  !    20 = CURL-LEAF MOUNTAIN MAHOGANY  MC  CERCOCARPUS LEDIFOLIUS
  !    21 = BIGTOOTH MAPLE               BI  ACER GRANDIDENTATUM
  !    22 = BOXELDER                     BE  ACER NEGUNDO
  !    23 = OTHER SOFTWOOD               OS
  !    24 = OTHER HARDWOOD               OH

  ! TYPE DECLARATIONS AND COMMON STATEMENT FOR CONTROL VARIABLES.

  COR2 = 1.
  HCOR2 = 1.
  RCOR2 = 1.0
  BKRAT = 0.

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

  ! COMMON STATEMENT FOR ESCOMN VARIABLE

  XMIN(1:MAXSP_TABLE) = [real :: 1.0, 1.0, 1.0, 0.5, 0.5, 6.0, 1.0, 0.5, 0.5, 1.0,&
       &0.5, 0.5, 0.5, 0.5, 0.5, 0.5, 0.5, 3.0, 3.0, 0.5,&
       &0.5, 3.0, 0.5, 0.5]
  DBHMID = [real :: 1.0,3.0,5.0,7.0,9.0,12.0,16.0,20.0,24.0,28.0]
  ISPSPE(1:NSPSPE_TABLE) = [integer :: 6,13,18,19,21,22]
  BNORML = [real :: spread(1.0,1,3),1.046,1.093,1.139,1.186,1.232,1.278,1.325,1.371,&
       &1.418,1.464,1.510,1.557,1.603,1.649,1.696,1.742,1.789]
  HHTMAX(1:MAXSP_TABLE) = [real :: 9.0, 9.0, 10.0, 7.0, 7.0, 16.0, 10.0, 7.0, 7.0, 10.0,&
       &6.0, 6.0, 10.0, 6.0, 6.0,  6.0,  9.0,16.0,16.0,  6.0,&
       &6.0,16.0,  9.0,10.0]
  IFORCD(1:MXFRCDS_TABLE) = [integer :: 401,407,408,410,418,419,  0,  0,  0,  0,&
       &0,  0,  0,  0,  0,  0,  0,  0,  0,  0]
  IFORST(1:MXFRCDS_TABLE) = 1

  !     OCURHT ZEROES OUT PROBABILITIES WHICH CANNOT OCCUR BY DEFINITION.
  !     (DIMENSIONED (16,MAXSP) WITH THE 16 BEING THE HABITAT TYPE GROUP
  !      AS SHOWN IN TABLE 3, PG 6, GTR INT-279) WHICH DOES NOT PERTAIN
  !      TO THE UT VARIANT)

  OCURHT(1:16,1:24) = 0.0

  !     OCURNF ZEROES OUT PROBABILITIES ON NATIONAL FORESTS BY SPECIES.
  !     (DIMENSIONED 20,MAXSP WITH THE 20 BEING 20 FOREST CODES SHOWN
  !      IN ARRAY IFORCD ABOVE AND MAPPED AS SHOWN IN ARRAY IFORST)

  OCURNF(1:20,1:24) = 0.0

  ! COMMON STATEMENT FOR PLOT VARIABLES.

  JSP(1:MAXSP_TABLE) = [character(len=4) :: &
       &'WB ',   'LM ',   'DF ',   'WF ',   'BS ',   'AS ',   'LP ',&
       &'ES ',   'AF ',   'PP ',   'PI ',   'WJ ',   'GO ',   'PM ',&
       &'RM ',   'UJ ',   'GB ',   'NC ',   'FC ',   'MC ',   'BI ',&
       &'BE ',   'OS ',   'OH ']

  FIAJSP(1:MAXSP_TABLE) = [character(len=4) :: &
       &'101',   '113',   '202',   '015',   '096',   '746',   '108',&
       &'093',   '019',   '122',   '106',   '064',   '814',   '133',&
       &'066',   '065',   '142',   '749',   '748',   '475',   '322',&
       &'313',   '299',   '998']

  PLNJSP(1:MAXSP_TABLE) = [character(len=6) :: &
       &'PIAL  ','PIFL2 ','PSME  ','ABCO  ','PIPU  ','POTR5 ','PICO  ',&
       &'PIEN  ','ABLA  ','PIPO  ','PIED  ','JUOC  ','QUGA  ','PIMO  ',&
       &'JUSC2 ','JUOS  ','PILO  ','POAN3 ','POFR2 ','CELE3 ','ACGR3 ',&
       &'ACNE2 ','2TN   ','2TB   ']

  NSP(1:MAXSP_TABLE,:) = reshape([character(len=4) :: 'WB1','LM1','DF1','WF1','BS1','AS1','LP1','ES1','AF1',&
       &'PP1','PI1','WJ1','GO1','PM1','RM1','UJ1','GB1','NC1',&
       &'FC1','MC1','BI1','BE1','OS1','OH1',&
       &'WB2','LM2','DF2','WF2','BS2','AS2','LP2','ES2','AF2',&
       &'PP2','PI2','WJ2','GO2','PM2','RM2','UJ2','GB2','NC2',&
       &'FC2','MC2','BI2','BE2','OS2','OH2',&
       &'WB3','LM3','DF3','WF3','BS3','AS3','LP3','ES3','AF3',&
       &'PP3','PI3','WJ3','GO3','PM3','RM3','UJ3','GB3','NC3',&
       &'FC3','MC3','BI3','BE3','OS3','OH3'], shape(NSP(1:MAXSP_TABLE,:)))
  JTYPE = 0

  ! COMMON STATEMENT FOR COEFFS VARIABLES

  HT1(1:MAXSP_TABLE) = [real :: &
       &4.1920,  4.1920,  4.5879,  4.3008,   4.5293,&
       &4.4421,  4.3767,  4.5293,  4.4717,   4.6024,&
       &3.2000,  3.2000,  3.2000,  3.2000,   3.2000,&
       &3.2000,  4.1920,  4.4421,  4.4421,   5.1520,&
       &4.7000,  4.4421,  4.2597,  3.2000]
  HT2(1:MAXSP_TABLE) = [real :: &
       &-5.1651, -5.1651, -8.9277, -6.8139,  -7.7725,&
       &-6.5405, -6.1281, -7.7725, -6.7387, -11.4693,&
       &-5.0000, -5.0000, -5.0000, -5.0000,  -5.0000,&
       &-5.0000, -5.1651, -6.5405, -6.5405, -13.5760,&
       &-6.3260, -6.5405, -9.3949, -5.0000]

  !  RESIDUAL ERROR ESTIMATES WERE MULTIPLIED BY 0.75 TO APPROXIMATE
  !  CORRECTION FOR MEASUREMENT ERROR; 6/11/91--WRW.

  SIGMAR(1:MAXSP_TABLE) = [real :: &
       &0.46710, 0.46710, 0.34418, 0.24060, 0.35168,&
       &0.37500, 0.28860, 0.35168, 0.28005, 0.27338,&
       &0.2,     0.2,     0.2,     0.2,     0.2,&
       &0.2,     0.2,     0.2,     0.2,  0.5357,&
       &0.5107,     0.2, 0.46710,     0.2]

  BREAK(1:MAXSP_TABLE) = [real :: &
       &3.,   3.,   3.,   3.,   3.,   3.,   3.,   3.,   3.,   3.,&
       &99.,  99.,  99.,  99.,  99.,  99.,  99.,   1.,   1.,  99.,&
       &99.,   1.,   3.,  99.]

  REGNBK = 2.999

  S0 = 55329D0
  SS = 55329.

  LSCRN = .false.
  JOSCRN = 6

  JOSUME = 13

  KOLIST = 27
  FSTOPEN = .false.

end subroutine BLKDAT_UT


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
!     BINDIMPL_UT RUNS FIRST: IT BINDS THE VARIANT'S EQUATION AND FIRE
!     IMPLEMENTATIONS TO THEIR DISPATCHERS (MOD12 + SP10, SP11 + MOD14).

subroutine BLKINIT() bind(C, name='fvsBlockDataInit')
  use BINDIMPL_UT_MOD, only: BINDIMPL_UT
  use CUBRDS_UT_MOD, only: CUBRDS_UT
  use FMCBLK_UT_MOD, only: FMCBLK_UT
  use RDBLK1UT_MOD, only: RDBLK1_UT
  use ESBLKD_STRP_MOD, only: ESBLKD_STRP
  implicit none

  ! Check the native initializer without changing its external linkage.
  interface
    subroutine BLKDAT_UT()
    end subroutine BLKDAT_UT
  end interface

  logical, save :: LDONE = .false.

  if (LDONE) return
  LDONE = .true.
  call BINDIMPL_UT
  call BLKDAT_UT
  call CUBRDS_UT
  call FMCBLK_UT
  call RDBLK1_UT
  call ESBLKD_STRP
end subroutine BLKINIT