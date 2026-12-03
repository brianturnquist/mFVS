!================================================!
!   Initialize model coefficients and defaults   !
!================================================!
! PN $Id$
subroutine BLKDAT_PN
  use NATIVE_EXTENTS_MOD, only: MAXSP_TABLE => MAXSP_PN, &
       &NSPSPE_TABLE => NSPSPE_PN, MXFRCDS_TABLE => MXFRCDS_PN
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

  XMIN(1:MAXSP_TABLE) = [real :: 1.0, spread(1.5,1,2), spread(1.0,1,7), 1.4, spread(1.0,1,3), 1.3, 1.5,&
       &spread(1.0,1,13), 1.5, spread(1.0,1,9)]
  ISPSPE(1:NSPSPE_TABLE) = [integer :: 17,21,22,23,24,25,26,27,28,33,34,35,36,37]
  HHTMAX(1:MAXSP_TABLE) = [real :: spread(20.0,1,21),50.0,spread(20.0,1,17)]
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

  ! COMMON STATEMENT FOR PLOT VARIABLES.

  !     SPECIES LIST FOR PACIFIC COAST VARIANT

  !     1 = PACIFIC SILVER FIR (SF)      ABIES AMABILIS
  !     2 = WHITE FIR (WF)               ABIES CONCOLOR
  !     3 = GRAND FIR (GF)               ABIES GRANDIS
  !     4 = SUBALPINE FIR (AF)           ABIES LASIOCARPA
  !     5 = CALIFORNIA RED FIR (RF)      ABIES MAGNIFICA
  !     6 = SITKA SPRUCE (SS)            PICEA SITCHENSIS
  !     7 = NOBLE FIR (NF)               ABIES PROCERA
  !     8 = ALASKA CEDAR (YC)            CALLITROPSIS NOOTKATENSIS
  !     9 = INCENSE CEDAR (IC)           LIBOCEDRUS DECURRENS
  !    10 = ENGELMANN SPRUCE (ES)        PICEA ENGELMANNII
  !    11 = LODGEPOLE PINE (LP)          PINUS CONTORTA
  !    12 = JEFFREY PINE (JP)            PINUS JEFFREYI
  !    13 = SUGAR PINE (SP)              PINUS LAMBERTIANA
  !    14 = WESTERN WHITE PINE (WP)      PINUS MONTICOLA
  !    15 = PONDEROSA PINE (PP)          PINUS PONDEROSA
  !    16 = DOUGLAS-FIR (DF)             PSEUDOTSUGA MENZIESII
  !    17 = REDWOOD (RW)                 SEQUOIA SEMPERVIRENS
  !    18 = WESTERN REDCEDAR (RC)        THUJA PLICATA
  !    19 = WESTERN HEMLOCK (WH)         TSUGA HETEROPHYLLA
  !    20 = MOUNTAIN HEMLOCK (MH)        TSUGA MERTENSIANA
  !    21 = BIGLEAF MAPLE (BM)           ACER MACROPHYLLUM
  !    22 = RED ALDER (RA)               ALNUS RUBRA
  !    23 = WHITE ALDER (WA)             ALNUS RHOMBIFOLIA
  !    24 = PAPER BIRCH (PB)             BETULA PAPYRIFERA
  !    25 = GIANT CHINQUAPIN (GC)        CHRYSOLEPIS CHRYSOPHYLLA
  !                                      var.  CHRYSOPHYLLA
  !    26 = QUAKING ASPEN (AS)           POPULUS TREMULOIDES
  !    27 = BLACK COTTONWOOD (CW)        POPULUS TRICHOCARPA
  !    28 = OREGON WHITE OAK (WO)        QUERCUS GARRYANA
  !    29 = WESTERN JUNIPER (WJ)         JUNIPERUS OCCIDENTALIS
  !    30 = SUBALPINE LARCH (LL)         LARIX LYALLII
  !    31 = WHITEBARK PINE (WB)          PINUS ALBICAULIS
  !    32 = KNOBCONE PINE (KP)           PINUS ATTENUATA
  !    33 = PACIFIC YEW (PY)             TAXUS BREVIFOLIA
  !    34 = PACIFIC DOGWOOD (DG)         CORNUS NUTTALLII
  !    35 = HAWTHORN (HT)                CRATAEGUS
  !    36 = BITTER CHERRY (CH)           PRUNUS EMARGINATA
  !    37 = WILLOW (WI)                  SALIX
  !    38 = ---
  !    39 = OTHER (OT)

  JSP(1:MAXSP_TABLE) = [character(len=4) :: &
       &'SF ',   'WF ',   'GF ',   'AF ',   'RF ',   'SS ',   'NF ',&
       &'YC ',   'IC ',   'ES ',   'LP ',   'JP ',   'SP ',   'WP ',&
       &'PP ',   'DF ',   'RW ',   'RC ',   'WH ',   'MH ',   'BM ',&
       &'RA ',   'WA ',   'PB ',   'GC ',   'AS ',   'CW ',   'WO ',&
       &'WJ ',   'LL ',   'WB ',   'KP ',   'PY ',   'DG ',   'HT ',&
       &'CH ',   'WI ',   '   ',   'OT ']

  FIAJSP(1:MAXSP_TABLE) = [character(len=4) :: &
       &'011',   '015',   '017',   '019',   '020',   '098',   '022',&
       &'042',   '081',   '093',   '108',   '116',   '117',   '119',&
       &'122',   '202',   '211',   '242',   '263',   '264',   '312',&
       &'351',   '352',   '375',   '431',   '746',   '747',   '815',&
       &'064',   '072',   '101',   '103',   '231',   '492',   '500',&
       &'768',   '920',   '   ',   '999']

  PLNJSP(1:MAXSP_TABLE) = [character(len=6) :: &
       &'ABAM  ','ABCO  ','ABGR  ','ABLA  ','ABMA  ','PISI  ','ABPR  ',&
       &'CANO9 ','CADE27','PIEN  ','PICO  ','PIJE  ','PILA  ','PIMO3 ',&
       &'PIPO  ','PSME  ','SESE3 ','THPL  ','TSHE  ','TSME  ','ACMA3 ',&
       &'ALRU2 ','ALRH2 ','BEPA  ','CHCHC4','POTR5 ','POBAT ','QUGA4 ',&
       &'JUOC  ','LALY  ','PIAL  ','PIAT  ','TABR2 ','CONU4 ','CRATA ',&
       &'PREM  ','SALIX ','      ','2TREE ']

  JTYPE = [integer :: 130,170,250,260,280,290,310,320,330,420,&
       &470,510,520,530,540,550,570,610,620,640,&
       &660,670,680,690,710,720,730,830,850,999,spread(0,1,92)]

  NSP(1:MAXSP_TABLE,:) = reshape([character(len=4) :: 'SF1','WF1','GF1','AF1','RF1','SS1','NF1','YC1',&
       &'IC1','ES1','LP1','JP1','SP1','WP1','PP1','DF1','RW1','RC1',&
       &'WH1','MH1','BM1','RA1','WA1','PB1','GC1','AS1','CW1','WO1','WJ1',&
       &'LL1','WB1','KP1','PY1','DG1','HT1','CH1','WI1','__1','OT1',&
       &'SF2','WF2','GF2','AF2','RF2','SS2','NF2','YC2',&
       &'IC2','ES2','LP2','JP2','SP2','WP2','PP2','DF2','RW2','RC2',&
       &'WH2','MH2','BM2','RA2','WA2','PB2','GC2','AS2','CW2','WO2','WJ2',&
       &'LL2','WB2','KP2','PY2','DG2','HT2','CH2','WI2','__2','OT2',&
       &'SF3','WF3','GF3','AF3','RF3','SS3','NF3','YC3',&
       &'IC3','ES3','LP3','JP3','SP3','WP3','PP3','DF3','RW3','RC3',&
       &'WH3','MH3','BM3','RA3','WA3','PB3','GC3','AS3','CW3','WO3','WJ3',&
       &'LL3','WB3','KP3','PY3','DG3','HT3','CH3','WI3','__3','OT3'], shape(NSP(1:MAXSP_TABLE,:)))

  ! COMMON STATEMENT FOR COEFFS VARIABLES

  !   HT1 AND HT2 ARE HEIGHT DUBBING COEFFICIENTS FOR TREES 5.0" DBH
  !   AND LARGER.

  HT1(1:MAXSP_TABLE) = [real :: &
       &5.487, spread(5.308,1,2), spread(5.313,1,2), 5.517, 5.327, 5.143, spread(5.188,1,2), 4.865,&
       &5.333, spread(5.382,1,2), 5.333, 5.563, 5.3401, 5.233, 5.355, 5.081,&
       &4.700, 4.875, spread(5.152,1,7), spread(5.188,1,4), spread(5.152,1,6)]

  HT2(1:MAXSP_TABLE) = [real :: &
       &-16.701, spread(-13.624,1,2), spread(-15.321,1,2), -17.944, -15.450, -13.497,&
       &spread(-13.801,1,2), -9.305, -17.762, spread(-15.866,1,2), -17.762, -16.475,&
       &-15.9354, -14.737, -13.878, -13.430, -6.326, -8.639,&
       &spread(-13.576,1,7), spread(-13.801,1,4), spread(-13.576,1,6)]

  !  SIGMAR VALUES FOR SF,SS,DF,RC,WH,RA MULTIPLIED BY .75
  !  TO CORRECT FOR BIAS IN THE FITTING PROCEDURE.
  !  **REFIT CHANGES SPCS SS,DF,RC,WH (1,6,16,18,19) DMD 060396
  !  **REFIT OF WO(28) by GOULD&HARRINGTON ESM 041910

  SIGMAR(1:MAXSP_TABLE) = [real :: &
       &0.3428, spread(0.4390,1,2), 0.3960, 0.3102, 0.3769, 0.4275,&
       &0.3931, spread(0.4842,1,2), 0.3690, 0.3222, spread(0.5494,1,2), 0.3222,&
       &0.2679, 0.6178, 0.3625, 0.3402, 0.3751, 0.5107,&
       &0.3328, spread(0.5357,1,5), 0.236, 0.5357, spread(0.4842,1,4), spread(0.5357,1,6)]

  ! DATA STATEMENTS FOR VARIABLES IN VARCOM COMMON BLOCK.

  !   HTT1 IS USED TO STORE THE HEIGHT DUBBING COEFFICIENTS FOR TREES
  !   LESS THAN 5.0" DBH.

  HTT1(1:MAXSP_TABLE,:) = reshape([real :: &

       !   HTT1(ISPC,1) IS USED TO STORE THE CONSTANT COEFFICIENT.

       &1.3134, spread(1.4769,1,2), 1.4261, spread(1.3526,1,2), 1.7100,&
       &spread(1.5907,1,3), 0.9717, 1.0756, spread(0.9717,1,2), 1.0756, 7.1391, 1.5907,&
       &2.3115, 1.3608, 1.2278, spread(0.0994,1,9), spread(1.5907,1,4), spread(0.0994,1,6),&

       !   HTT1(ISPC,2) IS USED TO STORE THE DBH COEFFICIENT.

       &0.3432, spread(0.3579,1,2), 0.3334, spread(0.3335,1,2), 0.2943, spread(0.3040,1,3),&
       &0.3934, 0.4369, spread(0.3934,1,2), 0.4369, 4.2891, 0.3040, 0.2370,&
       &0.6151, 0.4000, spread(4.9767,1,9), spread(0.3040,1,4), spread(4.9767,1,6),&

       !   HTT1(ISPC,3) IS USED TO STORE THE CR COEFFICIENT.

       &0.0366, spread(0.0,1,3), spread(0.0367,1,2), 0.0, spread(0.0,1,3), 0.0339, 0.0,&
       &spread(0.0339,1,2), 0.0, -0.7150, 0.0, -0.0556, spread(0.0,1,21),&

       !   HTT1(ISPC,4) IS USED TO STORE THE DBH SQUARED COEFFICIENT.

       &spread(0.0,1,15), 0.2750, spread(0.0,1,2), -0.0442, spread(0.0,1,20),&

       !   HTT1(ISPC,5) IS USED TO STORE THE DUMMY VARIABLE FOR
       !   MANAGED/UNMANAGED STANDS.

       &spread(0.0,1,6), 0.1054, spread(0.0,1,3), 0.3044, 0.0, spread(0.3044,1,2), 0.0,&
       &2.0393, 0.0, 0.3218, 0.0829, spread(0.0,1,20),&

       !   HTT1(ISPC,6) THRU HTT1(ISPC,9) ARE NOT USED. SET TO 0.0

       &spread(0.0,1,156)], shape(HTT1(1:MAXSP_TABLE,:)))

  REGNBK = 2.999

  S0 = 55329D0
  SS = 55329.

  LSCRN = .false.
  JOSCRN = 6

  JOSUME = 13

  KOLIST = 27
  FSTOPEN = .false.

end subroutine BLKDAT_PN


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
!     BINDIMPL_PN RUNS FIRST: IT BINDS THE VARIANT'S EQUATION AND FIRE
!     IMPLEMENTATIONS TO THEIR DISPATCHERS (MOD12 + SP10, SP11 + MOD14).

subroutine BLKINIT() bind(C, name='fvsBlockDataInit')
  use BINDIMPL_PN_MOD, only: BINDIMPL_PN
  use CUBRDS_WC_MOD, only: CUBRDS_WC
  use FMCBLK_PN_MOD, only: FMCBLK_PN
  use RDBLK1PN_MOD, only: RDBLK1_PN
  use ESBLKD_STRP_MOD, only: ESBLKD_STRP
  implicit none

  ! Check the native initializer without changing its external linkage.
  interface
    subroutine BLKDAT_PN()
    end subroutine BLKDAT_PN
  end interface

  logical, save :: LDONE = .false.

  if (LDONE) return
  LDONE = .true.
  call BINDIMPL_PN
  call BLKDAT_PN
  call CUBRDS_WC
  call FMCBLK_PN
  call RDBLK1_PN
  call ESBLKD_STRP
end subroutine BLKINIT