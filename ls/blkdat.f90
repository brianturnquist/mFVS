!================================================!
!   Initialize model coefficients and defaults   !
!================================================!
! LS $Id$
subroutine BLKDAT_LS
  use NATIVE_EXTENTS_MOD, only: MAXSP_TABLE => MAXSP_LS, &
       &NSPSPE_TABLE => NSPSPE_LS, MXFRCDS_TABLE => MXFRCDS_LS
  !  FORMERLY BLOCK DATA BLKDAT (SP07): ITS DATA STATEMENTS ARE NOW
  !  ASSIGNMENTS, RUN ONCE PER PROCESS BY THE VARIANT'S BLKINIT.
  implicit none

  !     SEE **MAIN** FOR DICTIONARY OF VARIABLE NAMES.

  !     COMMON STATEMENT FOR MODEL COEFFICIENTS WHICH ARE HABITAT
  !     AND SITE DEPENDENT.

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

  !  SPECIES SPECIFIC BARK RATIOS.  FROM RAILE, G.K. 1982. ESTIMATING
  !  STUMP VOLUME. RES. PAP. NC-224, 4 P.

  BKRAT(1:MAXSP_TABLE) = [real :: spread(.91,1,5),spread(.95,1,2),spread(.94,1,3),.95,spread(.91,1,3),spread(.94,1,2),.93,&
       &spread(.94,1,3),spread(.93,1,3),&
       &.94,.92,spread(.94,1,3),.92,spread(.91,1,4),spread(.92,1,3),spread(.94,1,3),spread(.92,1,3),spread(.94,1,6),&
       &spread(.92,1,20)]

  COR2 = 1.
  HCOR2 = 1.
  RCOR2 = 1.0

  TREFMT = '(I4,T1,I7,F6.0,I1,A3,F4.1,F3.1,2F3.0,F4.1,I1,3(I2,I2),2I1,I2,    &
       &2I3,2I1,F3.0)'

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

  !   HHTMAX, IFORST, OCURHT, AND OCURNF HAVE ALL BEEN SET TO ONE
  !   VALUE FOR THE LS VARIANT.

  XMIN(1:MAXSP_TABLE) = [real :: &
       &0.33, 0.33, 0.25, 0.25, 0.33, 0.25, 0.25, 0.33, 0.25, 0.50,&
       &0.33, 0.25, 0.25, 0.33, 0.33, 0.42, 0.42, 0.42, 1.00, 0.42,&
       &0.33, 0.33, 0.50, 0.42, 0.33, 0.25, 0.25, 0.25, 0.42, 0.33,&
       &0.33, 0.25, 0.33, 0.42, 0.33, 1.40, 0.50, 0.33, 0.33, 0.42,&
       &0.42, 0.42, 0.42, 0.50, 0.33, 0.33, 0.42, 0.58, 0.33, 0.33,&
       &0.25, 2.10, 0.42, 0.50, 0.25, 0.25, 0.25, 0.42, 0.33, 0.58,&
       &0.33, 2.10, 0.33, 4.70, 1.00, 2.10, 0.50, 2.10]

  HHTMAX(1:MAXSP_TABLE) = [real :: &
       &14., 20., 18., 18., 20., 18., 18., 20., 16., 24.,&
       &16., 16., 16., 16., 18., 24., 24., 18., 20., 26.,&
       &16., 12., 20., 22., 16., 16., 16., 14., 24., 16.,&
       &16., 14., 12., 20., 16., 20., 20., 14., 14., 20.,&
       &20., 24., 18., 20., 18., 20., 20., 24., 10., 16.,&
       &18., 20., 20., 20., 12., 18., 16., 20., 16., 24.,&
       &30., 20., 20., 20., 32., 20., 18., 20.]

  DBHMID = [real :: 1.0,3.0,5.0,7.0,9.0,12.0,16.0,20.0,24.0,28.0]
  BNORML = [real :: spread(1.0,1,3),1.046,1.093,1.139,1.186,1.232,&
       &1.278,1.325,1.371,1.418,1.464,1.510,1.557,1.603,1.649,1.696,&
       &1.742,1.789]
  IFORST(1:MXFRCDS_TABLE) = 1
  IFORCD(1:MXFRCDS_TABLE) = [integer :: 902,903,904,906,907,909,910,913,spread(0,1,12)]
  ISPSPE(1:NSPSPE_TABLE) = [integer :: 15,16,17,18,19,20,21,22,23,24,25,26,27,28,29,30,31,32,&
       &33,34,35,36,37,38,39,40,41,42,43,45,46,47,48,50,51,52,&
       &53,54,55,56,57,58,59,60,61,62,63,64,65,66,67,68]

  !     OCURHT ZEROES OUT PROBABILITIES WHICH CANNOT OCCUR BY DEFINITION.

  OCURHT(1:16,1:68) = 1.0

  !     OCURNF ZEROES OUT PROBABILITIES ON NATIONAL FORESTS BY SPECIES.

  OCURNF(1:20,1:68) = 1.0

  !  COMMON STATEMENT FOR PLOT VARIABLES.

  JSP(1:MAXSP_TABLE) = [character(len=4) :: &
       &'JP ',   'SC ',   'RN ',   'RP ',   'WP ',   'WS ',   'NS ',&
       &'BF ',   'BS ',   'TA ',   'WC ',   'EH ',   'OS ',   'RC ',&
       &'BA ',   'GA ',   'EC ',   'SV ',   'RM ',   'BC ',   'AE ',&
       &'RL ',   'RE ',   'YB ',   'BW ',   'SM ',   'BM ',   'AB ',&
       &'WA ',   'WO ',   'SW ',   'BR ',   'CK ',   'RO ',   'BO ',&
       &'NP ',   'BH ',   'PH ',   'SH ',   'BT ',   'QA ',   'BP ',&
       &'PB ',   '   ',   'BN ',   'WN ',   'HH ',   'BK ',   'OH ',&
       &'BE ',   'ST ',   'MM ',   'AH ',   'AC ',   'HK ',   'DW ',&
       &'HT ',   'AP ',   'BG ',   'SY ',   'PR ',   'CC ',   'PL ',&
       &'WI ',   'BL ',   'DM ',   'SS ',   'MA ']

  FIAJSP(1:MAXSP_TABLE) = [character(len=4) :: &
       &'105',   '130',   '125',   '125',   '129',   '094',   '091',&
       &'012',   '095',   '071',   '241',   '261',   '299',   '068',&
       &'543',   '544',   '742',   '317',   '316',   '762',   '972',&
       &'975',   '977',   '371',   '951',   '318',   '314',   '531',&
       &'541',   '802',   '804',   '823',   '826',   '833',   '837',&
       &'809',   '402',   '403',   '407',   '743',   '746',   '741',&
       &'375',   '   ',   '601',   '602',   '701',   '901',   '998',&
       &'313',   '315',   '319',   '391',   '421',   '462',   '491',&
       &'500',   '660',   '693',   '731',   '761',   '763',   '760',&
       &'920',   '922',   '923',   '931',   '935']

  PLNJSP(1:MAXSP_TABLE) = [character(len=6) :: &
       &'PIBA2 ','PISY  ','PIRE  ','PIRE  ','PIST  ','PIGL  ','PIAB  ',&
       &'ABBA  ','PIMA  ','LALA  ','THOC2 ','TSCA  ','2TN   ','JUVI  ',&
       &'FRNI  ','FRPE  ','PODE3 ','ACSA2 ','ACRU  ','PRSE2 ','ULAM  ',&
       &'ULRU  ','ULTH  ','BEAL2 ','TIAM  ','ACSA3 ','ACNI5 ','FAGR  ',&
       &'FRAM2 ','QUAL  ','QUBI  ','QUMA2 ','QUMU  ','QURU  ','QUVE  ',&
       &'QUEL  ','CACO15','CAGL8 ','CAOV2 ','POGR4 ','POTR5 ','POBA2 ',&
       &'BEPA  ','      ','JUCI  ','JUNI  ','OSVI  ','ROPS  ','2TB   ',&
       &'ACNE2 ','ACPE  ','ACSP2 ','CACA18','CADE12','CEOC  ','COFL2 ',&
       &'CRATA ','MALUS ','NYSY  ','PLOC  ','PRPE2 ','PRVI  ','PRUNU ',&
       &'SALIX ','SANI  ','SAERF ','SAAL5 ','SOAM3 ']

  JTYPE = 0

  NSP(1:MAXSP_TABLE,:) = reshape([character(len=4) :: 'JP1','SC1','RN1','RP1','WP1','WS1','NS1','BF1','BS1',&
       &'TA1','WC1','EH1','OS1','RC1','BA1','GA1','EC1','SV1',&
       &'RM1','BC1','AE1','RL1','RE1','YB1','BW1','SM1','BM1','AB1',&
       &'WA1','WO1','SW1','BR1','CK1','RO1','BO1','NP1','BH1','PH1',&
       &'SH1','BT1','QA1','BP1','PB1','__1','BN1','WN1','HH1','BK1',&
       &'OH1','BE1','ST1','MM1','AH1','AC1','HK1','DW1','HT1','AP1',&
       &'BG1','SY1','PR1','CC1','PL1','WI1','BL1','DM1','SS1','MA1',&
       &'JP2','SC2','RN2','RP2','WP2','WS2','NS2','BF2','BS2',&
       &'TA2','WC2','EH2','OS2','RC2','BA2','GA2','EC2','SV2',&
       &'RM2','BC2','AE2','RL2','RE2','YB2','BW2','SM2','BM2','AB2',&
       &'WA2','WO2','SW2','BR2','CK2','RO2','BO2','NP2','BH2','PH2',&
       &'SH2','BT2','QA2','BP2','PB2','__2','BN2','WN2','HH2','BK2',&
       &'OH2','BE2','ST2','MM2','AH2','AC2','HK2','DW2','HT2','AP2',&
       &'BG2','SY2','PR2','CC2','PL2','WI2','BL2','DM2','SS2','MA2',&
       &'JP3','SC3','RN3','RP3','WP3','WS3','NS3','BF3','BS3',&
       &'TA3','WC3','EH3','OS3','RC3','BA3','GA3','EC3','SV3',&
       &'RM3','BC3','AE3','RL3','RE3','YB3','BW3','SM3','BM3','AB3',&
       &'WA3','WO3','SW3','BR3','CK3','RO3','BO3','NP3','BH3','PH3',&
       &'SH3','BT3','QA3','BP3','PB3','__3','BN3','WN3','HH3','BK3',&
       &'OH3','BE3','ST3','MM3','AH3','AC3','HK3','DW3','HT3','AP3',&
       &'BG3','SY3','PR3','CC3','PL3','WI3','BL3','DM3','SS3','MA3'], shape(NSP(1:MAXSP_TABLE,:)))

  !     SPECIES LIST FOR LAKE STATES

  !     1 = JACK PINE (JP)
  !     2 = SCOTS PINE (SC)
  !     3 = RED PINE NATURAL (RN)
  !     4 = RED PINE PLANTATION (RP)
  !     5 = EASTERN WHITE PINE (WP)
  !     6 = WHITE SPRUCE (WS)
  !     7 = NORWAY SPRUCE (NS)
  !     8 = BALSAM FIR (BF)
  !     9 = BLACK SPRUCE (BS)
  !    10 = TAMARACK (TA)
  !    11 = ARBORVITAE (WC)
  !    12 = EASTERN HEMLOCK (EH)
  !    13 = OTHER SOFTWOOD (OS)
  !    14 = EASTERN REDCEDAR (RC)
  !    15 = BLACK ASH (BA)
  !    16 = GREEN ASH (GA)
  !    17 = EASTERN COTTONWOOD (EC)
  !    18 = SILVER MAPLE (SV)
  !    19 = RED MAPLE (RM)
  !    20 = BLACK CHERRY (BC)
  !    21 = AMERICAN ELM (AE)
  !    22 = SLIPPERY ELM (RL)
  !    23 = ROCK ELM (RE)
  !    24 = YELLOW BIRCH (YB)
  !    25 = AMERICAN BASSWOOD (BW)
  !    26 = SUGAR MAPLE (SM)
  !    27 = BLACK MAPLE (BM)
  !    28 = AMERICAN BEECH (AB)
  !    29 = WHITE ASH (WA)
  !    30 = WHITE OAK (WO)
  !    31 = SWAMP WHITE OAK (SW)
  !    32 = BUR OAK (BR)
  !    33 = CHINKAPIN OAK (CK)
  !    34 = NORTHERN RED OAK (RO)
  !    35 = BLACK OAK (BO)
  !    36 = NORTHERN PIN OAK (NP)
  !    37 = BITTERNUT HICKORY (BH)
  !    38 = PIGNUT HICKORY (PH)
  !    39 = SHAGBARK HICKORY (SH)
  !    40 = BIGTOOTH ASPEN (BT)
  !    41 = QUAKING ASPEN (QA)
  !    42 = BALSAM POPLAR (BP)
  !    43 = PAPER BIRCH (PB)
  !    44 = ---
  !    45 = BUTTERNUT (BN)
  !    46 = BLACK WALNUT (WN)
  !    47 = HOPHORNBEAM (HH)
  !    48 = BLACK LOCUST (BK)
  !    49 = OTHER HARDWOOD (OH)
  !    50 = BOXELDER (BE)
  !    51 = STRIPED MAPLE (ST)
  !    52 = MOUNTAIN MAPLE (MM)
  !    53 = AMERICAN HORNBEAM (AH)
  !    54 = AMERICAN CHESTNUT (AC)
  !    55 = COMMON HACKBERRY (HK)
  !    56 = FLOWERING DOGWOOD (DW)
  !    57 = HAWTHORN (HT)
  !    58 = APPLE (AP)
  !    59 = BLACKGUM (BG)
  !    60 = AMERICAN SYCAMORE (SY)
  !    61 = PIN CHERRY (PR)
  !    62 = CHOKECHERRY (CC)
  !    63 = PLUMS (PL)
  !    64 = WILLOW (WI)
  !    65 = BLACK WILLOW (BL)
  !    66 = MISSOURI RIVER WILLOW (DM)
  !    67 = SASSAFRAS (SS)
  !    68 = AMERICAN MOUNTAIN ASH (MA)

  !  SIGMAR ARE THE ERROR TERMS FOR DIAMETER GROWTH.  THESE COEFFICIENTS
  !  ARE THE ROOT MEAN SQUARE ERROR FOR EACH EQUATION.

  SIGMAR(1:MAXSP_TABLE) = [real :: &
       &0.68835, 0.68835, 0.60636, 0.60636, 0.70830,&
       &0.70822, 0.70822, 0.61382, 0.65838, 0.76397,&
       &0.65362, 0.55220, 0.60636, 0.60928, 0.69442,&
       &0.69442, 0.66929, 0.82798, 0.76018, 0.76018,&
       &0.73627, 0.73627, 0.73627, 0.74682, 0.87903,&
       &0.75768, 0.75768, 0.76422, 0.68998, 0.68559,&
       &0.68559, 0.68559, 0.68559, 0.64649, 0.65724,&
       &0.65724, 0.68733, 0.68733, 0.68733, 0.57092,&
       &0.59741, 0.59741, 0.74732, 0.74594, 0.74594,&
       &0.74594, 0.68272, 0.77412, 0.91254, 0.91254,&
       &0.91254, 0.91254, 0.68013, 0.68013, 0.65725,&
       &0.68013, 0.68013, 0.68013, 0.66815, 0.80347,&
       &0.68013, 0.68013, 0.68013, 0.80347, 0.80347,&
       &0.80347, 0.63500, 0.68013]

  !     DATA STATEMENTS FOR VARIABLES IN VARCOM COMMON BLOCK IN THE
  !     FOLLOWING DATA STATEMENTS

  HT1(1:MAXSP_TABLE) = [real :: &
       &4.5084,   4.5457,   4.5084,   4.5084,   4.6090,   4.5084,&
       &4.5084,   4.5084,   4.5084,   4.5084,   4.5084,   4.5084,&
       &4.0374,   4.4718,   4.6155,   4.6155,   4.9396,   4.5991,&
       &4.3379,   4.3286,   4.6008,   4.6238,   4.3744,   4.4388,&
       &4.5820,   4.4834,   4.4834,   4.4772,   4.5959,   4.5463,&
       &4.7342,   4.5225,   4.3420,   4.5202,   4.4747,   4.5225,&
       &4.5128,   4.5128,   4.5128,   4.9396,   4.5128,   4.5959,&
       &4.4388,   4.4834,   4.5018,   4.5018,   4.0322,   4.4299,&
       &4.4207,   4.5018,   4.4207,   4.4207,   4.0322,   4.9396,&
       &4.4207,   3.7301,   4.4207,   3.9678,   4.3802,   4.6355,&
       &4.4207,   4.4207,   3.9678,   4.4911,   4.4911,   4.4207,&
       &4.3383,   4.4207]

  HT2(1:MAXSP_TABLE) = [real :: &
       &-6.0116,  -6.8000,  -6.0116,  -6.0116,  -6.1896,  -6.0116,&
       &-6.0116,  -6.0116,  -6.0116,  -6.0116,  -6.0116,  -6.0116,&
       &-4.2964,  -5.0078,  -6.2945,  -6.2945,  -8.1838,  -6.6706,&
       &-3.8214,  -4.0922,  -7.2732,  -7.4847,  -4.5257,  -4.0872,&
       &-5.0903,  -4.5431,  -4.5431,  -4.7206,  -6.4497,  -5.2287,&
       &-6.2674,  -4.9401,  -5.1193,  -4.8896,  -4.8698,  -4.9401,&
       &-4.9918,  -4.9918,  -4.9918,  -8.1838,  -4.9918,  -6.4497,&
       &-4.0872,  -4.5431,  -5.6123,  -5.6123,  -3.0833,  -4.9920,&
       &-5.1435,  -5.6123,  -5.1435,  -5.1435,  -3.0833,  -8.1838,&
       &-5.1435,  -2.7758,  -5.1435,  -3.2510,  -4.7903,  -5.2776,&
       &-5.1435,  -5.1435,  -3.2510,  -5.7928,  -5.7928,  -5.1435,&
       &-4.5018,  -5.1435]

  REGNBK = 2.999

  S0 = 55329D0
  SS = 55329.

  LSCRN = .false.
  JOSCRN = 6

  JOSUME = 13

  KOLIST = 27
  FSTOPEN = .false.

end subroutine BLKDAT_LS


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
!     BINDIMPL_LS RUNS FIRST: IT BINDS THE VARIANT'S EQUATION AND FIRE
!     IMPLEMENTATIONS TO THEIR DISPATCHERS (MOD12 + SP10, SP11 + MOD14).

subroutine BLKINIT() bind(C, name='fvsBlockDataInit')
  use BINDIMPL_LS_MOD, only: BINDIMPL_LS
  use CUBRDS_LS_MOD, only: CUBRDS_LS
  use FMCBLK_LS_MOD, only: FMCBLK_LS
  use ESBLKD_STRP_MOD, only: ESBLKD_STRP
  implicit none

  ! Check the native initializer without changing its external linkage.
  interface
    subroutine BLKDAT_LS()
    end subroutine BLKDAT_LS
  end interface

  logical, save :: LDONE = .false.

  if (LDONE) return
  LDONE = .true.
  call BINDIMPL_LS
  call BLKDAT_LS
  call CUBRDS_LS
  call FMCBLK_LS
  call ESBLKD_STRP
end subroutine BLKINIT