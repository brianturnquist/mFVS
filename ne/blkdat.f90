!================================================!
!   Initialize model coefficients and defaults   !
!================================================!
! NE $Id$
subroutine BLKDAT_NE
  use NATIVE_EXTENTS_MOD, only: MAXSP_TABLE => MAXSP_NE, &
       &NSPSPE_TABLE => NSPSPE_NE, MXFRCDS_TABLE => MXFRCDS_NE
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

  !  SPECIES SPECIFIC BARK RATIOS

  BKRAT(1:MAXSP_TABLE) = [real :: .9349,.9349,.956,spread(.9324,1,4),.920,.920,.890,.964,&
       &spread(.950,1,4),spread(.934,1,2),spread(.964,1,8),.950,spread(.920,1,3),spread(.948,1,3),spread(.948,1,2),&
       &spread(.900,1,5),.950,spread(.900,1,5),spread(.900,1,3),spread(.900,1,5),.940,spread(.910,1,5),spread(.900,1,4),&
       &spread(.880,1,3),spread(.900,1,2),spread(.900,1,2),spread(.900,1,27),spread(.900,1,11)]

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

  !   HHTMAX, IFORST, OCURHT, AND OCURNF HAVE ALL BEEN SET TO ONE
  !   VALUE FOR THE NE VARIANT.

  XMIN(1:MAXSP_TABLE) = [real :: &
       &.33, .50, .25, .25, .25, .25, .25, .25, .33, .25,&
       &.42, .33, .33, .33, .33, .25, .25, .25, .33, .25,&
       &.25, .42, .25, .33, .25, 1.0, .25, .25, .42, .42,&
       &.42, .33, .42, .42, .33, .33, .33, .33, .33, .25,&
       &.42, .42, .33, .42, .42, .42, .33, .33, .42, .42,&
       &.42, .42, .42, .42, .33, .25, .33, .25, .33, .33,&
       &.25, .33, .25, .33, .33, .33, .42, .33, .33, .33,&
       &.33, .25, .25, .25, .25, .25, .25, .33, .33, .25,&
       &.42, .42, .42, .33, .33, .33, .33, .58, .25, .58,&
       &1.0, .50, .33, .33, .33, .33, .33, .33, .33, .25,&
       &1.0, .42, .42, .25, .25, .42, .33, .33]
  HHTMAX(1:MAXSP_TABLE) = [real :: &
       &20., 24., 18., 16., 18., 16., 16., 18., 20., 14.,&
       &14., 16., 16., 16., 16., 16., 16., 16., 14., 14.,&
       &16., 18., 12., 20., 16., 20., 16., 16., 18., 22.,&
       &20., 18., 18., 18., 14., 14., 14., 14., 18., 14.,&
       &24., 24., 18., 24., 28., 24., 18., 20., 20., 24.,&
       &24., 20., 20., 26., 16., 14., 12., 12., 16., 16.,&
       &14., 16., 14., 16., 16., 12., 20., 16., 16., 14.,&
       &16., 12., 12., 12., 12., 12., 12., 18., 20., 12.,&
       &20., 20., 20., 20., 16., 16., 16., 24., 14., 24.,&
       &32., 18., 16., 16., 16., 16., 12., 10., 16., 18.,&
       &30., 20., 20., 18., 16., 20., 20., 30.]
  DBHMID = [real :: 1.0,3.0,5.0,7.0,9.0,12.0,16.0,20.0,24.0,28.0]
  BNORML = [real :: spread(1.0,1,3),1.046,1.093,1.139,1.186,1.232,&
       &1.278,1.325,1.371,1.418,1.464,1.510,1.557,1.603,1.649,1.696,&
       &1.742,1.789]
  IFORST(1:MXFRCDS_TABLE) = 1
  IFORCD(1:MXFRCDS_TABLE) = [integer :: 911,919,920,921,922,spread(0,1,15)]
  ISPSPE(1:NSPSPE_TABLE) = [integer :: 20,26,27,28,29,30,31,32,33,34,35,36,37,38,39,40,41,42,&
       &43,44,45,46,47,48,49,50,51,52,53,54,55,56,57,58,59,60,&
       &61,62,63,64,65,66,67,68,69,70,72,73,74,75,76,77,78,79,&
       &80,81,82,83,84,85,86,87,88,89,90,91,92,93,94,95,96,97,&
       &99,100,101,102,103,104,105,106,107,108]

  !     OCURHT ZEROES OUT PROBABILITIES WHICH CANNOT OCCUR BY DEFINITION.

  OCURHT(1:16,1:MAXSP_TABLE) = 1.0

  !     OCURNF ZEROES OUT PROBABILITIES ON NATIONAL FORESTS BY SPECIES.

  OCURNF(1:20,1:MAXSP_TABLE) = 1.0

  ! COMMON STATEMENT FOR PLOT VARIABLES.

  JSP(1:MAXSP_TABLE) = [character(len=4) :: &
       &'BF ',   'TA ',   'WS ',   'RS ',   'NS ',   'BS ',   'PI ',&
       &'RN ',   'WP ',   'LP ',   'VP ',   'WC ',   'AW ',   'RC ',&
       &'JU ',   'EH ',   'HM ',   'OP ',   'JP ',   'SP ',   'TM ',&
       &'PP ',   'PD ',   'SC ',   'OS ',   'RM ',   'SM ',   'BM ',&
       &'SV ',   'YB ',   'SB ',   'RB ',   'PB ',   'GB ',   'HI ',&
       &'PH ',   'SL ',   'SH ',   'MH ',   'AB ',   'AS ',   'WA ',&
       &'BA ',   'GA ',   'PA ',   'YP ',   'SU ',   'CT ',   'QA ',&
       &'BP ',   'EC ',   'BT ',   'PY ',   'BC ',   'WO ',   'BR ',&
       &'CK ',   'PO ',   'OK ',   'SO ',   'QI ',   'WK ',   'PN ',&
       &'CO ',   'SW ',   'SN ',   'RO ',   'SK ',   'BO ',   'CB ',&
       &'   ',   'BU ',   'YY ',   'WR ',   'HK ',   'PS ',   'HY ',&
       &'BN ',   'WN ',   'OO ',   'MG ',   'MV ',   'AP ',   'WT ',&
       &'BG ',   'SD ',   'PW ',   'SY ',   'WL ',   'BK ',   'BL ',&
       &'SS ',   'BW ',   'WB ',   'EL ',   'AE ',   'RL ',   'OH ',&
       &'BE ',   'ST ',   'AI ',   'SE ',   'AH ',   'DW ',   'HT ',&
       &'HH ',   'PL ',   'PR ']

  FIAJSP(1:MAXSP_TABLE) = [character(len=4) :: &
       &'012',   '071',   '094',   '097',   '091',   '095',   '090',&
       &'125',   '129',   '131',   '132',   '241',   '043',   '068',&
       &'057',   '261',   '260',   '100',   '105',   '110',   '123',&
       &'126',   '128',   '130',   '299',   '316',   '318',   '314',&
       &'317',   '371',   '372',   '373',   '375',   '379',   '400',&
       &'403',   '405',   '407',   '409',   '531',   '540',   '541',&
       &'543',   '544',   '545',   '621',   '611',   '651',   '746',&
       &'741',   '742',   '743',   '744',   '762',   '802',   '823',&
       &'826',   '835',   '800',   '806',   '817',   '827',   '830',&
       &'832',   '804',   '825',   '833',   '812',   '837',   '813',&
       &'   ',   '330',   '332',   '374',   '462',   '521',   '591',&
       &'601',   '602',   '641',   '650',   '653',   '660',   '691',&
       &'693',   '711',   '712',   '731',   '831',   '901',   '922',&
       &'931',   '951',   '952',   '970',   '972',   '975',   '998',&
       &'313',   '315',   '341',   '356',   '391',   '491',   '500',&
       &'701',   '760',   '761']

  PLNJSP(1:MAXSP_TABLE) = [character(len=6) :: &
       &'ABBA  ','LALA  ','PIGL  ','PIRU  ','PIAB  ','PIMA  ','PICEA ',&
       &'PIRE  ','PIST  ','PITA  ','PIVI2 ','THOC2 ','CHTH2 ','JUVI  ',&
       &'JUNIP ','TSCA  ','TSUGA ','PINUS ','PIBA2 ','PIEC2 ','PIPU5 ',&
       &'PIRI  ','PISE  ','PISY  ','2TN   ','ACRU  ','ACSA3 ','ACNI5 ',&
       &'ACSA2 ','BEAL2 ','BELE  ','BENI  ','BEPA  ','BEPO  ','CARYA ',&
       &'CAGL8 ','CALA21','CAOV2 ','CAAL27','FAGR  ','FRAXI ','FRAM2 ',&
       &'FRNI  ','FRPE  ','FRPR  ','LITU  ','LIST2 ','MAAC  ','POTR5 ',&
       &'POBA2 ','PODE3 ','POGR4 ','POHE4 ','PRSE2 ','QUAL  ','QUMA2 ',&
       &'QUMU  ','QUST  ','QUERC ','QUCO2 ','QUIM  ','QUNI  ','QUPA2 ',&
       &'QUPR2 ','QUBI  ','QUMI  ','QURU  ','QUFA  ','QUVE  ','QUPA5 ',&
       &'      ','AESCU ','AEFL  ','BEOC2 ','CEOC  ','DIVI5 ','ILOP  ',&
       &'JUCI  ','JUNI  ','MAPO  ','MAGNO ','MAVI2 ','MALUS ','NYAQ2 ',&
       &'NYSY  ','OXAR  ','PATO2 ','PLOC  ','QUPH  ','ROPS  ','SANI  ',&
       &'SAAL5 ','TIAM  ','TIAMH ','ULMUS ','ULAM  ','ULRU  ','2TB   ',&
       &'ACNE2 ','ACPE  ','AIAL  ','AMELA ','CACA18','COFL2 ','CRATA ',&
       &'OSVI  ','PRUNU ','PRPE2 ']

  JTYPE = [integer :: 130,170,250,260,280,290,310,320,330,420,&
       &470,510,520,530,540,550,570,610,620,640,&
       &660,670,680,690,710,720,730,830,850,999,spread(0,1,92)]

  NSP(1:MAXSP_TABLE,:) = reshape([character(len=4) :: 'BF1','TA1','WS1','RS1','NS1','BS1','PI1','RN1','WP1',&
       &'LP1','VP1','WC1','AW1','RC1','JU1','EH1','HM1','OP1','JP1',&
       &'SP1','TM1','PP1','PD1','SC1','OS1','RM1','SM1','BM1','SV1',&
       &'YB1','SB1','RB1','PB1','GB1','HI1','PH1','SL1','SH1','MH1',&
       &'AB1','AS1','WA1','BA1','GA1','PA1','YP1','SU1','CT1','QA1',&
       &'BP1','EC1','BT1','PY1','BC1','WO1','BR1','CK1','PO1','OK1',&
       &'SO1','QI1','WK1','PN1','CO1','SW1','SN1','RO1','SK1','BO1',&
       &'CB1','__1','BU1','YY1','WR1','HK1','PS1','HY1','BN1','WN1',&
       &'OO1','MG1','MV1','AP1','WT1','BG1','SD1','PW1','SY1','WL1',&
       &'BK1','BL1','SS1','BW1','WB1','EL1','AE1','RL1','OH1','BE1','ST1',&
       &'AI1','SE1','AH1','DW1','HT1','HH1','PL1','PR1','BF2','TA2','WS2',&
       &'RS2','NS2','BS2','PI2','RN2','WP2','LP2','VP2','WC2','AW2',&
       &'RC2','JU2','EH2','HM2','OP2','JP2','SP2','TM2','PP2','PD2',&
       &'SC2','OS2','RM2','SM2','BM2','SV2','YB2','SB2','RB2','PB2',&
       &'GB2','HI2','PH2','SL2','SH2','MH2','AB2','AS2','WA2','BA2',&
       &'GA2','PA2','YP2','SU2','CT2','QA2','BP2','EC2','BT2','PY2',&
       &'BC2','WO2','BR2','CK2','PO2','OK2','SO2','QI2','WK2','PN2',&
       &'CO2','SW2','SN2','RO2','SK2','BO2','CB2','__2','BU2','YY2',&
       &'WR2','HK2','PS2','HY2','BN2','WN2','OO2','MG2','MV2','AP2',&
       &'WT2','BG2','SD2','PW2','SY2','WL2','BK2','BL2','SS2','BW2',&
       &'WB2','EL2','AE2','RL2','OH2','BE2','ST2','AI2','SE2','AH2','DW2',&
       &'HT2','HH2','PL2','PR2','BF3','TA3','WS3','RS3','NS3','BS3','PI3',&
       &'RN3','WP3','LP3','VP3','WC3','AW3','RC3','JU3','EH3','HM3',&
       &'OP3','JP3','SP3','TM3','PP3','PD3','SC3','OS3','RM3','SM3',&
       &'BM3','SV3','YB3','SB3','RB3','PB3','GB3','HI3','PH3','SL3',&
       &'SH3','MH3','AB3','AS3','WA3','BA3','GA3','PA3','YP3','SU3',&
       &'CT3','QA3','BP3','EC3','BT3','PY3','BC3','WO3','BR3','CK3',&
       &'PO3','OK3','SO3','QI3','WK3','PN3','CO3','SW3','SN3','RO3',&
       &'SK3','BO3','CB3','__3','BU3','YY3','WR3','HK3','PS3','HY3',&
       &'BN3','WN3','OO3','MG3','MV3','AP3','WT3','BG3','SD3','PW3',&
       &'SY3','WL3','BK3','BL3','SS3','BW3','WB3','EL3','AE3','RL3',&
       &'OH3','BE3','ST3','AI3','SE3','AH3','DW3','HT3','HH3','PL3',&
       &'PR3'], shape(NSP(1:MAXSP_TABLE,:)))

  !     SPECIES LIST FOR NORTHEASTERN UNITED STATES

  !     1 = BALSAM FIR (BF)
  !     2 = TAMARACK (TA)
  !     3 = WHITE SPRUCE (WS)
  !     4 = RED SPRUCE (RS)
  !     5 = NORWAY SPRUCE (NS)
  !     6 = BLACK SPRUCE (BS)
  !     7 = SPRUCE (PI)
  !     8 = RED PINE (RN)
  !     9 = EASTERN WHITE PINE (WP)
  !    10 = LOBLOLLY PINE (LP)
  !    11 = VIRGINIA PINE (VP)
  !    12 = ARBORVITAE (WC)
  !    13 = ATLANTIC WHITE CEDAR (AW)
  !    14 = EASTERN REDCEDAR (RC)
  !    15 = JUNIPER (JU)
  !    16 = EASTERN HEMLOCK (EH)
  !    17 = HEMLOCK (HM)
  !    18 = PINE (OP)
  !    19 = JACK PINE (JP)
  !    20 = SHORLEAF PINE (SP)
  !    21 = TABLE MOUNTAIN PINE (TM)
  !    22 = PITCH PINE (PP)
  !    23 = POND PINE (PD)
  !    24 = SCOTCH PINE (SC)
  !    25 = OTHER SOFTWOOD (OS)
  !    26 = RED MAPLE (RM)
  !    27 = SUGAR MAPLE (SM)
  !    28 = BLACK MAPLE (BM)
  !    29 = SILVER MAPLE (SV)
  !    30 = YELLOW BIRCH (YB)
  !    31 = SWEET BIRCH (SB)
  !    32 = RIVER BIRCH (RB)
  !    33 = PAPER BIRCH (PB)
  !    34 = GRAY BIRCH (GB)
  !    35 = HYBRID HICKORY (HI)
  !    36 = PIGNUT HICKORY (PH)
  !    37 = SHELLBARK HICKORY (SL)
  !    38 = SHAGBARK HICKORY (SH)
  !    39 = MOCKERNUT HICKORY (MH)
  !    40 = AMERICAN BEECH (AB)
  !    41 = ASH (AS)
  !    42 = WHITE ASH (WA)
  !    43 = BLACK ASH (BA)
  !    44 = GREEN ASH (GA)
  !    45 = PUMPKIN ASH (PA)
  !    46 = TULIPTREE (YP)
  !    47 = SWEETGUM (SU)
  !    48 = CUCUMBER TREE (CT)
  !    49 = QUAKING ASPEN (QA)
  !    50 = BALSAM POPLAR (BP)
  !    51 = EASTERN COTTONWOOD (EC)
  !    52 = BIGTOOTH ASPEN (BT)
  !    53 = SWAMP COTTONWOOD (PY)
  !    54 = BLACK CHERRY (BC)
  !    55 = WHITE OAK (WO)
  !    56 = BUR OAK (BR)
  !    57 = CHINKAPIN OAK (CK)
  !    58 = POST OAK (PO)
  !    59 = OAK (OK)
  !    60 = SCARLET OAK (SO)
  !    61 = SHINGLE OAK (QI)
  !    62 = WATER OAK (WK)
  !    63 = PIN OAK (PN)
  !    64 = CHESTNUT OAK (CO)
  !    65 = SWAMP WHITE OAK (SW)
  !    66 = SWAMP CHESTNUT OAK (SN)
  !    67 = NORTHERN RED OAK (RO)
  !    68 = SOUTHERN RED OAK (SK)
  !    69 = BLACK OAK (BO)
  !    70 = CHERRYBARK OAK (CB)
  !    71 = ---
  !    72 = BUCKEYE (BU)
  !    73 = YELLOW BUCKEYE (YY)
  !    74 = WATER BIRCH (WR)
  !    75 = COMMON HACKBERRY (HK)
  !    76 = COMMON PERSIMMON (PS)
  !    77 = AMERICAN HOLLY (HY)
  !    78 = BUTTERNUT (BN)
  !    79 = BLACK WALNUT (WN)
  !    80 = OSAGE-ORANGE (OO)
  !    81 = MAGNOLIA (MG)
  !    82 = SWEETBAY (MV)
  !    83 = APPLE (AP)
  !    84 = WATER TUPELO (WT)
  !    85 = BLACKGUM (BG)
  !    86 = SOURWOOD (SD)
  !    87 = PRINCESSTREE (PW)
  !    88 = AMERICAN SYCAMORE (SY)
  !    89 = WILLOW OAK (WL)
  !    90 = BLACK LOCUST (BK)
  !    91 = BLACK WILLOW (BL)
  !    92 = SASSAFRAS (SS)
  !    93 = AMERICAN BASSWOOD (BW)
  !    94 = WHITE BASSWOOD (WB)
  !    95 = ELM (EL)
  !    96 = AMERICAN ELM (AE)
  !    97 = SLIPPERY ELM (RL)
  !    98 = OTHER HARDWOOD (OH)
  !    99 = BOXELDER (BE)
  !   100 = STRIPED MAPLE (ST)
  !   101 = TREE OF HEAVEN (AI)
  !   102 = SERVICEBERRY (SE)
  !   103 = AMERICAN HORNBEAM (AH)
  !   104 = FLOWERING DOGWOOD (DW)
  !   105 = HAWTHORN (HT)
  !   106 = HOPHORNBEAM (HH)
  !   107 = PLUMS (PL)
  !   108 = PIN CHERRY (PR)

  !  SIGMAR ARE THE ERROR TERMS FOR DIAMETER GROWTH. THESE VALUES
  !  ARE THE ANNUAL ROOT MEAN SQUARE ERROR FOR EACH SPECIES EXPANDED
  !  TO A 10-YR BASIS BY TAKING THE RATIO OF ANNUAL ERROR TO 10-YR
  !  ERROR BY SPECIES IN THE CS-TWIGS PUBLICATIONS, AND EXPANDING
  !  THE NE-TWIGS ANNUAL VALUES BY THAT FACTOR.

  SIGMAR(1:MAXSP_TABLE) = [real :: .016,.025,.025,spread(.022,1,4),.058,.071,.053,.036,spread(.019,1,4),&
       &spread(.025,1,2),spread(.036,1,8),.112,spread(.093,1,3),spread(.102,1,3),spread(.074,1,2),spread(.029,1,5),.054,&
       &spread(.063,1,5),&
       &spread(.189,1,3),spread(.070,1,5),.075,spread(.066,1,5),spread(.091,1,4),spread(.069,1,3),spread(.153,1,2),&
       &spread(.108,1,2),&
       &spread(.040,1,27),spread(.027,1,11)]

  REGNBK = 2.999

  S0 = 55329D0
  SS = 55329.

  LSCRN = .false.
  JOSCRN = 6

  JOSUME = 13

  KOLIST = 27
  FSTOPEN = .false.

end subroutine BLKDAT_NE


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
!     BINDIMPL_NE RUNS FIRST: IT BINDS THE VARIANT'S EQUATION AND FIRE
!     IMPLEMENTATIONS TO THEIR DISPATCHERS (MOD12 + SP10, SP11 + MOD14).

subroutine BLKINIT() bind(C, name='fvsBlockDataInit')
  use BINDIMPL_NE_MOD, only: BINDIMPL_NE
  use CUBRDS_NE_MOD, only: CUBRDS_NE
  use FMCBLK_NE_MOD, only: FMCBLK_NE
  use ESBLKD_STRP_MOD, only: ESBLKD_STRP
  implicit none

  ! Check the native initializer without changing its external linkage.
  interface
    subroutine BLKDAT_NE()
    end subroutine BLKDAT_NE
  end interface

  logical, save :: LDONE = .false.

  if (LDONE) return
  LDONE = .true.
  call BINDIMPL_NE
  call BLKDAT_NE
  call CUBRDS_NE
  call FMCBLK_NE
  call ESBLKD_STRP
end subroutine BLKINIT