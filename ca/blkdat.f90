!================================================!
!   Initialize model coefficients and defaults   !
!================================================!
! CA $Id$
subroutine BLKDAT_CA
  use NATIVE_EXTENTS_MOD, only: MAXSP_TABLE => MAXSP_CA, &
       &NSPSPE_TABLE => NSPSPE_CA, MXFRCDS_TABLE => MXFRCDS_CA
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
  include 'FVSSTDCM.f90'

  !     TYPE DECLARATIONS AND COMMON STATEMENT FOR CONTROL VARIABLES.

  COR2(1:MAXSP_TABLE) = 1.
  HCOR2(1:MAXSP_TABLE) = 1.
  RCOR2(1:MAXSP_TABLE) = 1.0
  BKRAT(1:MAXSP_TABLE) = 1.0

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

  XMIN(1:MAXSP_TABLE) = [real :: 0.5, 0.5, 0.3, 0.8, 0.8, 0.8, 0.8, 0.3, 0.5, 1.2,&
       &1.0, 1.0, 1.0, 1.0, 1.0, 0.8, 0.8, 1.0, 0.8, 1.2,&
       &1.0, 0.5, 1.0, 0.3, 0.8, 1.0, 0.5, 1.0, 1.0, 0.8,&
       &1.0, 0.8, 1.0, 0.5, 0.8, 0.8, 0.5, 0.8, 0.5, 0.8,&
       &1.0, 0.5, 1.0, 1.2, 1.2, 1.0, 0.3, 0.5,0.75, 1.0]

  ISPSPE(1:NSPSPE_TABLE) = [integer :: 24,26,27,28,29,30,31,32,33,34,&
       &35,36,37,38,39,40,41,42,43,44,&
       &45,46,47,48,50]

  HHTMAX(1:MAXSP_TABLE) = 20.0

  DBHMID = [real :: 1.0,3.0,5.0,7.0,9.0,12.0,16.0,20.0,24.0,28.0]
  BNORML = [real :: spread(1.0,1,3),1.046,1.093,1.139,1.186,1.232,1.278,1.325,1.371,&
       &1.418,1.464,1.510,1.557,1.603,1.649,1.696,1.742,1.789]
  IFORCD(1:MXFRCDS_TABLE) = [integer :: 0,  0,  0,  0,  0,  0,  0,  0,  0,  0,&
       &0,  0,  0,  0,  0,  0,  0,  0,  0,  0]
  IFORST(1:MXFRCDS_TABLE) = [integer :: 0,  0,  0,  0,  0,  0,  0,  0,  0,  0,&
       &0,  0,  0,  0,  0,  0,  0,  0,  0,  0]

  !     OCURHT ZEROES OUT PROBABILITIES WHICH CANNOT OCCUR BY DEFINITION.

  OCURHT(1:16,1:MAXSP_TABLE) = 0.0

  !     OCURNF ZEROES OUT PROBABILITIES ON NATIONAL FORESTS BY SPECIES.

  OCURNF(1:20,1:MAXSP_TABLE) = 0.0

  !     COMMON STATEMENT FOR PLOT VARIABLES.

  !     SPECIES LIST FOR ICASCA VARIANT

  !     1 = PORT ORFORD CEDAR (PC)          CHAMAECYPARIS LAWSONIANA
  !     2 = INCENSE CEDAR (IC)              LIBOCEDRUS DECURRENS
  !     3 = WESTERN REDCEDAR (RC)           THUJA PLICATA
  !     4 = WHITE FIR (WF)                  ABIES CONCOLOR
  !     5 = CALIFORNIA RED FIR (RF)         ABIES MAGNIFICA
  !     6 = SHASTA RED FIR (SH)             ABIES xSHASTENSIS
  !     7 = DOUGLAS-FIR (DF)                PSEUDOTSUGA MENZIESII
  !     8 = WESTERN HEMLOCK (WH)            TSUGA HETEROPHYLLA
  !     9 = MOUNTAIN HEMLOCK (MH)           TSUGA MERTENSIANA
  !    10 = WHITEBARK PINE (WB)             PINUS ALBICAULIS
  !    11 = KNOBCONE PINE (KP)              PINUS ATTENUATA
  !    12 = LODGEPOLE PINE (LP)             PINUS CONTORTA
  !    13 = COULTER PINE (CP)               PINUS COULTERI
  !    14 = LIMBER PINE (LM)                PINUS FLEXILIS
  !    15 = JEFFREY PINE (JP)               PINUS JEFFREYI
  !    16 = SUGAR PINE (SP)                 PINUS LAMBERTIANA
  !    17 = WESTERN WHITE PINE (WP)         PINUS MONTICOLA
  !    18 = PONDEROSA PINE (PP)             PINUS PONDEROSA
  !    19 = MONTEREY PINE (MP)              PINUS RADIATA
  !    20 = CALIFORNIA FOOTHILL PINE (GP)   PINUS SABINIANA
  !    21 = WESTERN JUNIPER (WJ)            JUNIPERUS OCCIDENTALIS
  !    22 = BREWER SPRUCE (BR)              PICEA BREWERIANA
  !    23 = GIANT SEQUOIA (GS)              SEQUOIADENDRON GIGANTEUM
  !    24 = PACIFIC YEW (PY)                TAXUS BREVIFOLIA
  !    25 = OTHER SOFTWOOD (OS)
  !    26 = CALIFORNIA LIVE OAK (LO)        QUERCUS AGRIFOLIA
  !    27 = CANYON LIVE OAK (CY)            QUERCUS CHRYSOLEPSIS
  !    28 = BLUE OAK (BL)                   QUERCUS DOUGLASII
  !    29 = ENGELMANN OAK (EO)              QUERCUS ENGELMANNI
  !    30 = OREGON WHITE OAK (WO)           QUERCUS GARRYANA
  !    31 = CALIFORNIA BLACK OAK (BO)       QUERCUS KELLOGGII
  !    32 = VALLEY OAK (VO)                 QUERCUS LOBATA
  !    33 = INTERIOR LIVE OAK (IO)          QUERCUS WISLIZENII
  !    34 = BIGLEAF MAPLE (BM)              ACER MACROPHYLLUM
  !    35 = CALIFORNIA BUCKEYE (BU)         AESCULUS CALIFORNICA
  !    36 = RED ALDER (RA)                  ALNUS RUBRA
  !    37 = PACIFIC MADRONE (MA)            ARBUTUS MENZIESII
  !    38 = GIANT CHINQUAPIN (GC)           CHRYSOLEPIS CHRYSOPHYLLA
  !                                         var. CHRYSOPHYLLA
  !    39 = PACIFIC DOGWOOD (DG)            CORNUS NUTTALLII
  !    40 = OREGON ASH (FL)                 FRAXINUS LATIFOLIA
  !    41 = WALNUT (WN)                     JUGLANS
  !    42 = TANOAK (TO)                     LITHOCARPUS DENSIFLORUS
  !    43 = CALIFORNIA SYCAMORE (SY)        PLATANUS RACEMOSA
  !    44 = QUAKING ASPEN (AS)              POPULUS TREMULOIDES
  !    45 = BLACK COTTONWOOD (CW)           POPULUS BALSAMIFERA ssp.
  !                                         trichocarpa
  !    46 = WILLOW (WI)                     SALIX
  !    47 = CALIFORNIA NUTMEG (CN)          TORREYA CALIFORNICA
  !    48 = CALIFORNIA LAUREL (CL)          UMBELLULARIA CALIFORNICA
  !    49 = OTHER HARDWOOD (OH)
  !    50 = REDWOOD (RW)                    SEQUIOA SEMPERVIRENS

  JSP(1:MAXSP_TABLE) = [character(len=4) :: &
       &'PC ',   'IC ',   'RC ',   'WF ',   'RF ',   'SH ',   'DF ',&
       &'WH ',   'MH ',   'WB ',   'KP ',   'LP ',   'CP ',   'LM ',&
       &'JP ',   'SP ',   'WP ',   'PP ',   'MP ',   'GP ',   'WJ ',&
       &'BR ',   'GS ',   'PY ',   'OS ',   'LO ',   'CY ',   'BL ',&
       &'EO ',   'WO ',   'BO ',   'VO ',   'IO ',   'BM ',   'BU ',&
       &'RA ',   'MA ',   'GC ',   'DG ',   'FL ',   'WN ',   'TO ',&
       &'SY ',   'AS ',   'CW ',   'WI ',   'CN ',   'CL ',   'OH ',&
       &'RW ']

  FIAJSP(1:MAXSP_TABLE) = [character(len=4) :: &
       &'041',   '081',   '242',   '015',   '020',   '021',   '202',&
       &'263',   '264',   '101',   '103',   '108',   '109',   '113',&
       &'116',   '117',   '119',   '122',   '124',   '127',   '064',&
       &'092',   '212',   '231',   '299',   '801',   '805',   '807',&
       &'811',   '815',   '818',   '821',   '839',   '312',   '333',&
       &'351',   '361',   '431',   '492',   '542',   '600',   '631',&
       &'730',   '746',   '747',   '920',   '251',   '981',   '998',&
       &'211']

  PLNJSP(1:MAXSP_TABLE) = [character(len=6) :: &
       &'CHLA  ','CADE27','THPL  ','ABCO  ','ABMA  ','ABSH  ','PSME  ',&
       &'TSHE  ','TSME  ','PIAL  ','PIAT  ','PICO  ','PICO3 ','PIFL2 ',&
       &'PIJE  ','PILA  ','PIMO3 ','PIPO  ','PIRA2 ','PISA2 ','JUOC  ',&
       &'PIBR  ','SEGI2 ','TABR2 ','2TN   ','QUAG  ','QUCH2 ','QUDO  ',&
       &'QUEN  ','QUGA4 ','QUKE  ','QULO  ','QUWI2 ','ACMA3 ','AECA  ',&
       &'ALRU2 ','ARME  ','CHCHC4','CONU4 ','FRLA  ','JUGLA ','LIDE3 ',&
       &'PLRA  ','POTR5 ','POBAT ','SALIX ','TOCA  ','UMCA  ','2TB   ',&
       &'SESE3 ']

  JTYPE = [integer :: 130,170,250,260,280,290,310,320,330,420,&
       &470,510,520,530,540,550,570,610,620,640,&
       &660,670,680,690,710,720,730,830,850,999,spread(0,1,92)]

  NSP(1:MAXSP_TABLE,1) = [character(len=4) :: &
       &'PC1','IC1','RC1','WF1','RF1','SH1','DF1','WH1','MH1','WB1',&
       &'KP1','LP1','CP1','LM1','JP1','SP1','WP1','PP1','MP1','GP1',&
       &'WJ1','BR1','GS1','PY1','OS1','LO1','CY1','BL1','EO1','WO1',&
       &'BO1','VO1','IO1','BM1','BU1','RA1','MA1','GC1','DG1','FL1',&
       &'WN1','TO1','SY1','AS1','CW1','WI1','CN1','CL1','OH1','RW1']
  NSP(1:MAXSP_TABLE,2) = [character(len=4) :: &
       &'PC2','IC2','RC2','WF2','RF2','SH2','DF2','WH2','MH2','WB2',&
       &'KP2','LP2','CP2','LM2','JP2','SP2','WP2','PP2','MP2','GP2',&
       &'WJ2','BR2','GS2','PY2','OS2','LO2','CY2','BL2','EO2','WO2',&
       &'BO2','VO2','IO2','BM2','BU2','RA2','MA2','GC2','DG2','FL2',&
       &'WN2','TO2','SY2','AS2','CW2','WI2','CN2','CL2','OH2','RW2']
  NSP(1:MAXSP_TABLE,3) = [character(len=4) :: &
       &'PC3','IC3','RC3','WF3','RF3','SH3','DF3','WH3','MH3','WB3',&
       &'KP3','LP3','CP3','LM3','JP3','SP3','WP3','PP3','MP3','GP3',&
       &'WJ3','BR3','GS3','PY3','OS3','LO3','CY3','BL3','EO3','WO3',&
       &'BO3','VO3','IO3','BM3','BU3','RA3','MA3','GC3','DG3','FL3',&
       &'WN3','TO3','SY3','AS3','CW3','WI3','CN3','CL3','OH3','RW3']

  !   COMMON STATEMENT FOR COEFFS VARIABLES

  !   HT1 AND HT2 ARE HEIGHT DUBBING COEFFICIENTS FOR TREES 5.0" DBH
  !   AND LARGER.

  HT1(1:MAXSP_TABLE) = [real :: &
       &4.7874,   5.2052,   4.7874,   5.2180,   5.2973,   5.2973,&
       &5.3076,   4.7874,   4.7874,   4.7874,   4.6843,   4.8358,&
       &4.7874,   4.7874,   5.1419,   5.3371,   5.2649,   5.3820,&
       &4.7874,   4.6236,   4.7874,   4.7874,   5.3401,   4.7874,&
       &4.7874,   4.6618,   4.6618,   4.6618,   4.6618,   3.8314,&
       &4.4907,   4.6618,   4.6618,   4.6618,   4.6618,   4.6618,&
       &4.4809,   4.6618,   4.6618,   4.6618,   4.6618,   4.6618,&
       &4.6618,   4.6618,   4.6618,   4.6618,   4.6618,   4.6618,&
       &4.6618,   5.3401]

  HT2(1:MAXSP_TABLE) = [real :: &
       &-7.3170, -20.1443,  -7.3170, -14.8682, -17.2042, -17.2042,&
       &-14.4740,  -7.3170,  -7.3170,  -7.3170,  -6.5516,  -9.2077,&
       &-7.3170,  -7.3170, -19.8143, -19.3151, -15.5907, -20.4097,&
       &-7.3170, -13.0049,  -7.3170,  -7.3170, -15.9354,  -7.3170,&
       &-7.3170,  -8.3312,  -8.3312,  -8.3312,  -8.3312,  -4.8221,&
       &-7.7030,  -8.3312,  -8.3312,  -8.3312,  -8.3312,  -8.3312,&
       &-7.5989,  -8.3312,  -8.3312,  -8.3312,  -8.3312,  -8.3312,&
       &-8.3312,  -8.3312,  -8.3312,  -8.3312,  -8.3312,  -8.3312,&
       &-8.3312, -15.9354]

  !  RESIDUAL ERROR ESTIMATES MULTIPLIED BY 0.75 TO APPROXIMATE
  !  CORRECTION FOR MEASUREMENT ERROR
  !  GIANT SEQUOIA VALUE (#23) SAME AS REDWOOD (#50)

  SIGMAR(1:MAXSP_TABLE) = [real :: &
       &0.4936, 0.4936, 0.4936, 0.4391, 0.4112, 0.4112, 0.4791,&
       &0.4687, 0.4687, 0.4169, 0.4392, 0.4169, 0.4392, 0.4392,&
       &0.4458, 0.4687, 0.4745, 0.4458, 0.4458, 0.4392, 0.4392,&
       &0.4391, 0.6178, 0.4392, 0.4458, 0.5998, 0.5998, 0.5998,&
       &0.5998, 0.5998, 0.5998, 0.5998, 0.5998, 0.5998, 0.5998,&
       &0.5998, 0.6608, 0.6608, 0.6608, 0.5998, 0.5998, 0.5166,&
       &0.5998, 0.5998, 0.5998, 0.5998, 0.4392, 0.5998, 0.5998,&
       &0.6178]

  !   DATA STATEMENTS FOR VARIABLES IN VARCOM COMMON BLOCK.

  !   LOAD ARRAY HTT1(MAXSP,9) WITH SINGLE DATA STATEMENT.
  !   ORDER OF LOAD IS ROWS 1-50, COL 1; ROWS 1-50, COL 2; ROWS 1-50, COL 3...

  HTT1(1:MAXSP_TABLE,:) = 0.

  REGNBK = 2.999

  S0 = 55329D0
  SS = 55329.

  LSCRN = .false.
  JOSCRN = 6

  JOSUME = 13

  KOLIST = 27
  FSTOPEN = .false.

end subroutine BLKDAT_CA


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
!     BINDIMPL_CA RUNS FIRST: IT BINDS THE VARIANT'S EQUATION AND FIRE
!     IMPLEMENTATIONS TO THEIR DISPATCHERS (MOD12 + SP10, SP11 + MOD14).

subroutine BLKINIT() bind(C, name='fvsBlockDataInit')
  use BINDIMPL_CA_MOD, only: BINDIMPL_CA
  use CUBRDS_CA_MOD, only: CUBRDS_CA
  use FMCBLK_CA_MOD, only: FMCBLK_CA
  use ESBLKD_STRP_MOD, only: ESBLKD_STRP
  implicit none

  ! Check the native initializer without changing its external linkage.
  interface
    subroutine BLKDAT_CA()
    end subroutine BLKDAT_CA
  end interface

  logical, save :: LDONE = .false.

  if (LDONE) return
  LDONE = .true.
  call BINDIMPL_CA
  call BLKDAT_CA
  call CUBRDS_CA
  call FMCBLK_CA
  call ESBLKD_STRP
end subroutine BLKINIT