!================================================!
!   Initialize model coefficients and defaults   !
!================================================!
! SO $Id$
subroutine BLKDAT_SO
  use NATIVE_EXTENTS_MOD, only: MAXSP_TABLE => MAXSP_SO, &
       &NSPSPE_TABLE => NSPSPE_SO, MXFRCDS_TABLE => MXFRCDS_SO
  !  FORMERLY BLOCK DATA BLKDAT (SP07): ITS DATA STATEMENTS ARE NOW
  !  ASSIGNMENTS, RUN ONCE PER PROCESS BY THE VARIANT'S BLKINIT.
  implicit none

  !     SEE **MAIN** FOR DICTIONARY OF VARIABLE NAMES.

  !     COMMON STATEMENT FOR MODEL COEFFICIENTS WHICH ARE HABITAT
  !     AND SITE DEPENDENT.

  ! Common blocks
  include 'PRGPRM.f90'
  include 'ESCOMN.f90'
  include 'COEFFS.f90'
  include 'PDEN.f90'
  include 'ECON.f90'
  include 'HTCAL.f90'
  include 'CONTRL.f90'
  include 'PLOT.f90'
  include 'RANCOM.f90'
  include 'SCREEN.f90'
  include 'VARCOM.f90'
  include 'FVSSTDCM.f90'

  ! Variables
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

  !     DATA STATEMENT FOR ESCOMN

  XMIN(1:MAXSP_TABLE) = [real :: 1.0, 1.0, 1.5, 1.5, 0.5, 0.5, 1.5, 0.5, 0.8, 1.3,&
       &0.5, 1.5, 0.8, 0.5, 1.0, 1.0, 1.0, 0.5, 1.0, 1.0,&
       &1.0, 1.0, 1.0, 6.0, 1.0, 1.0, 1.5, 1.0, 1.0, 1.0,&
       &1.0,1.5,1.0]
  DBHMID = [real :: 1.0, 3.0, 5.0, 7.0, 9.0, 12.0, 16.0, 20.0, 24.0,&
       &28.0]
  ISPSPE(1:NSPSPE_TABLE) = [integer :: 20,21,22,23,24,25,26,27,28,29,31]
  BNORML = [real :: spread(1.0,1,3),1.046,1.093,1.139,1.186,1.232,&
       &1.278,1.325,1.371,1.418,1.464,1.510,1.557,1.603,1.649,1.696,&
       &1.742,1.789]
  HHTMAX(1:MAXSP_TABLE) = [real :: 23.0,27.0,21.0,21.0,22.0,20.0,20.0,18.0,20.0,17.0,&
       &6.0,21.0,20.0,21.0,20.0,23.0,27.0,22.0,20.0,20.0,&
       &20.0,50.0,20.0,16.0,20.0,20.0,20.0,20.0,20.0,20.0,&
       &20.0,21.0,20.0]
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
  OCURHT(1:16,12:30) = reshape([real :: &
       &spread(0.0,1,16),&
       &spread(0.0,1,16),&
       &spread(0.0,1,16),&
       &spread(0.0,1,16),&
       &spread(0.0,1,16),&
       &spread(0.0,1,16),&
       &spread(0.0,1,16),&
       &spread(0.0,1,16),&
       &spread(0.0,1,16),&
       &spread(0.0,1,16),&
       &spread(0.0,1,16),&
       &spread(0.0,1,16),&
       &spread(0.0,1,16),&
       &spread(0.0,1,16),&
       &spread(0.0,1,16),&
       &spread(0.0,1,16),&
       &spread(0.0,1,16),&
       &spread(0.0,1,16),&
       &spread(0.0,1,16)], shape(OCURHT(1:16,12:30)))
  OCURHT(1:16,31:MAXSP_TABLE) = reshape([real :: &
       &spread(0.0,1,16),&
       &spread(0.0,1,16),&
       &spread(0.0,1,16)], shape(OCURHT(1:16,31:MAXSP_TABLE)))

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
  OCURNF(1:20,12:30) = reshape([real :: &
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
       &spread(0.0,1,20),&
       &spread(0.0,1,20),&
       &spread(0.0,1,20),&
       &spread(0.0,1,20),&
       &spread(0.0,1,20),&
       &spread(0.0,1,20),&
       &spread(0.0,1,20),&
       &spread(0.0,1,20)], shape(OCURNF(1:20,12:30)))
  OCURNF(1:20,31:MAXSP_TABLE) = reshape([real :: &
       &spread(0.0,1,20),&
       &spread(0.0,1,20),&
       &spread(0.0,1,20)], shape(OCURNF(1:20,31:MAXSP_TABLE)))

  !     COMMON STATEMENT FOR PLOT VARIABLES.

  !     COMMON STATEMENT FOR PLOT VARIABLES.

  !     SPECIES LIST FOR SORNEC-33 VARIANT.

  !     1 = WESTERN WHITE PINE        (WP)   PINUS MONTICOLA
  !     2 = SUGAR PINE                (SP)   PINUS LAMBERTIANA
  !     3 = DOUGLAS-FIR               (DF)   PSEUDOTSUGA MENZIESII
  !     4 = WHITE FIR                 (WF)   ABIES CONCOLOR (SO - WF/GF)
  !     5 = MOUNTAIN HEMLOCK          (MH)   TSUGA MERTENSIANA
  !     6 = INCENSE CEDAR             (IC)   CALOCEDRUS DECURRENS
  !     7 = LODGEPOLE PINE            (LP)   PINUS CONTORTA
  !     8 = ENGELMANN SPRUCE          (ES)   PICEA ENGELMANNII
  !     9 = SHASTA RED FIR            (SH)   ABIES xSHASTENSIS(FROM CA)
  !    10 = PONDEROSA PINE            (PP)   PINUS PONDEROSA
  !    11 = WESTERN JUNIPER           (WJ)   JUNIPERUS OCCIDENTALIS
  !    12 = GRAND FIR                 (GF)   ABIES GRANDIS (SO - WF/GF)
  !    13 = SUBALPINE FIR             (AF)   ABIES LASIOCARPA
  !    14 = PACIFIC SILVER FIR        (SF)   ABIES AMABILIS (FROM EC)
  !    15 = NOBLE FIR                 (NF)   ABIES PROCERA (FROM WC)
  !    16 = WHITEBARK PINE            (WB)   PINUS ALBICAULIS (FROM TT)
  !    17 = WESTERN LARCH             (WL)   LARIX OCCIDENTALIS (FROM EC)
  !    18 = WESTERN REDCEDAR          (RC)   THUJA PLICATA (FROM EC)
  !    19 = WESTERN HEMLOCK           (WH)   TSUGA HETEROPHYLLA (FROM WC)
  !    20 = PACIFIC YEW               (PY)   TAXUS BREVIFOLIA (FROM WC)
  !    21 = WHITE ALDER               (WA)   ALNUS RHOMBIFOLIA (FROM WC)
  !    22 = RED ALDER                 (RA)   ALNUS RUBRA (FROM WC)
  !    23 = BIGLEAF MAPLE             (BM)   ACER MACROPHYLLUM (FROM WC)
  !    24 = QUAKING ASPEN             (AS)   POPULUS TREMULOIDES (FROM UT)
  !    25 = BLACK COTTONWOOD          (CW)   POPULUS BALSAMIFERA SSP.
  !                                          TRICHOCARPA (FROM WC)
  !    26 = BITTER CHERRY             (CH)   PRUNUS EMARGINATA (FROM WC)
  !    27 = OREGON WHITE OAK          (WO)   QUERCUS GARRYANA (FROM CA)
  !    28 = WILLOW                    (WI)   SALIX (FROM WC)
  !    29 = GIANT CHINQUAPIN          (GC)   CHRYSOLEPIS CHRYSOPHYLLA
  !                                          var. CHRYSOPHYLLA (FROM WC)
  !    30 = CURL-LEAF MOUNTAIN MAHOGANY (MC) CERCOCARPUS LEDIFOLIUS
  !                                          (FROM WC)
  !    31 = BIRCHLEAF MOUNTAIN MAHOGANY (MB) CERCOCARPUS MONTANUS VAR
  !                                          GLABER (FROM WC)
  !    32 = OTHER SOFTWOOD            (OS)   DOUGLAS-FIR (DF) (FROM SO) updated to 299 02/2022
  !    33 = OTHER HARDWOOD            (OH)   MISC. HARDWOOD (FROM WC)

  JSP(1:MAXSP_TABLE) = [character(len=4) :: &
       &'WP ','SP ','DF ','WF ','MH ','IC ','LP ','ES ','SH ','PP ',&
       &'WJ ','GF ','AF ','SF ','NF ','WB ','WL ','RC ','WH ','PY ',&
       &'WA ','RA ','BM ','AS ','CW ','CH ','WO ','WI ','GC ','MC ',&
       &'MB ','OS ','OH ']

  FIAJSP(1:MAXSP_TABLE) = [character(len=4) :: &
       &'119','117','202','015','264','081','108','093','021','122',&
       &'064','017','019','011','022','101','073','242','263','231',&
       &'352','351','312','746','747','768','815','920','431','475',&
       &'478','299','998']

  PLNJSP(1:MAXSP_TABLE) = [character(len=6) :: &
       &'PIMO3 ','PILA  ','PSME  ','ABCO  ','TSME  ',&
       &'CADE27','PICO  ','PIEN  ','ABSH  ','PIPO  ',&
       &'JUOC  ','ABGR  ','ABLA  ','ABAM  ','ABPR  ',&
       &'PIAL  ','LAOC  ','THPL  ','TSHE  ','TABR2 ',&
       &'ALRH2 ','ALRU2 ','ACMA3 ','POTR5 ','POBAT ',&
       &'PREM  ','QUGA4 ','SALIX ','CHCHC4','CELE3 ',&
       &'CEMOG ','2TN   ','2TB   ']

  JTYPE = [integer :: 130,170,250,260,280,290,310,320,330,420,&
       &470,510,520,530,540,550,570,610,620,640,&
       &660,670,680,690,710,720,730,830,850,999,spread(0,1,92)]

  NSP(1:MAXSP_TABLE,:) = reshape([character(len=4) :: &
       &'WP1','SP1','DF1','WF1','MH1','IC1','LP1','ES1','SH1','PP1',&
       &'WJ1','GF1','AF1','SF1','NF1','WB1','WL1','RC1','WH1','PY1',&
       &'WA1','RA1','BM1','AS1','CW1','CH1','WO1','WI1','GC1','MC1',&
       &'MB1','OS1','OH1',&
       &'WP2','SP2','DF2','WF2','MH2','IC2','LP2','ES2','SH2','PP2',&
       &'WJ2','GF2','AF2','SF2','NF2','WB2','WL2','RC2','WH2','PY2',&
       &'WA2','RA2','BM2','AS2','CW2','CH2','WO2','WI2','GC2','MC2',&
       &'MB2','OS2','OH2',&
       &'WP3','SP3','DF3','WF3','MH3','IC3','LP3','ES3','SH3','PP3',&
       &'WJ3','GF3','AF3','SF3','NF3','WB3','WL3','RC3','WH3','PY3',&
       &'WA3','RA3','BM3','AS3','CW3','CH3','WO3','WI3','GC3','MC3',&
       &'MB3','OS3','OH3'], shape(NSP(1:MAXSP_TABLE,:)))

  SIGMAR(1:MAXSP_TABLE) = [real :: &
       &0.26248, 0.26795, 0.27398, 0.26064, 0.28256,&
       &0.26601, 0.34451, 0.51620,  0.4112, 0.29512,&
       &0.34663, 0.26064, 0.25900, 0.34663,  0.4275,&
       &0.34663, 0.34663, 0.34663,  0.4104,  0.4842,&
       &0.5357,  0.7487,  0.5107, 0.34663,  0.5357,&
       &0.5357,  0.5998,  0.5357,  0.5357,  0.5357,&
       &0.5357, 0.27398,  0.5357]

  !  HT1 AND HT2 ARE DEFAULT COEFICIENTS FOR HEIGHT DIAMETER RELATIONSHIP
  !  FOR TREES 5.0" DBH AND LARGER (SPECIES FROM WC, HT), AND ALL TREES
  !  (ALL OTHER SPECIES)

  HT1(1:MAXSP_TABLE) = [real :: &
       &0.0000,   0.0000,   0.0000,   0.0000,   0.0000,&
       &0.0000,   0.0000,   0.0000,   5.2973,   0.0000,&
       &3.2000,   0.0000,   0.0000,    5.032,   5.3270,&
       &4.1920,    4.961,    4.896,   5.2980,   5.1880,&
       &5.1520,   4.8860,   4.7000,   4.4421,   5.1520,&
       &5.1520,   3.8314,   5.1520,   5.1520,   5.1520,&
       &5.1520,   0.0000,   5.1520]

  HT2(1:MAXSP_TABLE) = [real :: &
       &0.0000,   0.0000,   0.0000,   0.0000,   0.0000,&
       &0.0000,   0.0000,   0.0000, -17.2042,   0.0000,&
       &-5.0000,   0.0000,   0.0000,  -10.482, -15.4500,&
       &-5.1651,   -8.247,   -8.391, -13.2400, -13.8010,&
       &-13.5760,  -8.7920,  -6.3260,  -6.5405, -13.5760,&
       &-13.5760,  -4.8221, -13.5760, -13.5760, -13.5760,&
       &-13.5760,   0.0000, -13.5760]

  !     DATA STATEMENTS FOR VARIABLES IN VARCOM COMMON BLOCK IN THE
  !     FOLLOWING DATA STATEMENTS, DF IS USED FOR OT, AND WF FOR RC

  HTT1(1:MAXSP_TABLE,1:2) = reshape([real :: &
       &4.8898, 5.0176, 5.0796, 4.7835, 4.8901,&
       &4.5214, 4.6409, 5.2149, 0.0000, 4.6267,&
       &0.0000, 4.7835, 5.1088, 0.0000, 1.7100,&
       &0.0000, 0.0000, 0.0000, 1.3608, 1.5907,&
       &0.0994, 0.0994, 0.0994, 0.0000, 0.0994,&
       &0.0994, 0.0000, 0.0994, 0.0994, 0.0994,&
       &0.0994, 5.0796, 0.0994,&

       &4.8898, 5.0176, 5.0796, 4.7835, 4.8901,&
       &4.5214, 4.6409, 5.2149, 0.0000, 4.6267,&
       &0.0000, 4.7835, 5.1088, 0.0000, 0.2943,&
       &0.0000, 0.0000, 0.0000, 0.6151, 0.3040,&
       &4.9767, 4.9767, 4.9767, 0.0000, 4.9767,&
       &4.9767, 0.0000, 4.9767, 4.9767, 4.9767,&
       &4.9767, 5.0796, 4.9767], shape(HTT1(1:MAXSP_TABLE,1:2)))

  HTT1(1:MAXSP_TABLE,3:4) = reshape([real :: &
       &4.8898, 5.0176, 5.0796, 4.7835, 4.8901,&
       &4.5214, 4.6900, 5.2149, 0.0000, 4.7790,&
       &0.0000, 4.7835, 5.1088, 0.0000, 0.0000,&
       &0.0000, 0.0000, 0.0000, 0.0000, 0.0000,&
       &0.0000, 0.0000, 0.0000, 0.0000, 0.0000,&
       &0.0000, 0.0000, 0.0000, 0.0000, 0.0000,&
       &0.0000, 5.0796, 0.0000,&

       &4.8898, 5.0176, 5.1560, 4.9516, 4.8901,&
       &4.7459, 4.6900, 5.2149, 0.0000, 4.7790,&
       &0.0000, 4.9516, 5.0964, 0.0000, 0.0000,&
       &0.0000, 0.0000, 0.0000,-0.0442, 0.0000,&
       &0.0000, 0.0000, 0.0000, 0.0000, 0.0000,&
       &0.0000, 0.0000, 0.0000, 0.0000, 0.0000,&
       &0.0000, 5.1560, 0.0000], shape(HTT1(1:MAXSP_TABLE,3:4)))

  HTT1(1:MAXSP_TABLE,5:6) = reshape([real :: &
       &4.8898, 5.0176, 5.1560, 4.9516, 4.8901,&
       &4.7459, 4.6900, 5.2149, 0.0000, 4.7790,&
       &0.0000, 4.9516, 5.0964, 0.0000, 0.1054,&
       &0.0000, 0.0000, 0.0000, 0.0829, 0.0000,&
       &0.0000, 0.0000, 0.0000, 0.0000, 0.0000,&
       &0.0000, 0.0000, 0.0000, 0.0000, 0.0000,&
       &0.0000, 5.1560, 0.0000,&

       &4.8898, 5.0176, 5.1560, 4.9516, 4.8901,&
       &4.7459, 4.6900, 5.2149, 0.0000, 4.7790,&
       &0.0000, 4.9516, 5.0964, 0.0000, 0.0000,&
       &0.0000, 0.0000, 0.0000, 0.0000, 0.0000,&
       &0.0000, 0.0000, 0.0000, 0.0000, 0.0000,&
       &0.0000, 0.0000, 0.0000, 0.0000, 0.0000,&
       &0.0000, 5.1560, 0.0000], shape(HTT1(1:MAXSP_TABLE,5:6)))

  HTT1(1:MAXSP_TABLE,7:8) = reshape([real :: &
       &4.7886, 5.0176, 5.0594, 4.9516, 4.8901,&
       &4.7459, 4.6312, 5.2149, 0.0000, 4.5112,&
       &0.0000, 4.9516, 5.0146, 0.0000, 0.0000,&
       &0.0000, 0.0000, 0.0000, 0.0000, 0.0000,&
       &0.0000, 0.0000, 0.0000, 0.0000, 0.0000,&
       &0.0000, 0.0000, 0.0000, 0.0000, 0.0000,&
       &0.0000, 5.0594, 0.0000,&

       &4.7886, 5.0176, 5.0594, 4.7776, 4.8901,&
       &4.7459, 4.6312, 5.2149, 0.0000, 4.5112,&
       &0.0000, 4.7776, 5.0146, 0.0000, 0.0000,&
       &0.0000, 0.0000, 0.0000, 0.0000, 0.0000,&
       &0.0000, 0.0000, 0.0000, 0.0000, 0.0000,&
       &0.0000, 0.0000, 0.0000, 0.0000, 0.0000,&
       &0.0000, 5.0594, 0.0000], shape(HTT1(1:MAXSP_TABLE,7:8)))

  HTT1(1:MAXSP_TABLE,9:9) = reshape([real :: &
       &4.7886, 5.0176, 5.0594, 4.7776, 4.8901,&
       &4.7459, 4.6312, 5.2149, 0.0000, 4.5112,&
       &0.0000, 4.7776, 5.0146, 0.0000, 0.0000,&
       &0.0000, 0.0000, 0.0000, 0.0000, 0.0000,&
       &0.0000, 0.0000, 0.0000, 0.0000, 0.0000,&
       &0.0000, 0.0000, 0.0000, 0.0000, 0.0000,&
       &0.0000, 5.0594, 0.0000], shape(HTT1(1:MAXSP_TABLE,9:9)))

  !  THE HTT2 ARRAY IS USED FOR SO11 SPECIES ONLY

  HTT2(1:MAXSP_TABLE,1:2) = reshape([real :: &
       &-9.1437,-13.3096, -9.9304, -9.6402,-11.7015,&
       &-10.4749, -6.9563,-14.2828,  0.0000, -8.4404,&
       &0.0000, -9.6402,-12.1890,  0.0000,  0.0000,&
       &0.0000,  0.0000,  0.0000,  0.0000,  0.0000,&
       &0.0000,  0.0000,  0.0000,  0.0000,  0.0000,&
       &0.0000,  0.0000,  0.0000,  0.0000,  0.0000,&
       &0.0000, -9.9304,  0.0000,&

       &-9.1437,-13.3096, -9.9304, -9.6402,-11.7015,&
       &-10.4749, -6.9563,-14.2828,  0.0000, -8.4404,&
       &0.0000, -9.6402,-12.1890,  0.0000,  0.0000,&
       &0.0000,  0.0000,  0.0000,  0.0000,  0.0000,&
       &0.0000,  0.0000,  0.0000,  0.0000,  0.0000,&
       &0.0000,  0.0000,  0.0000,  0.0000,  0.0000,&
       &0.0000, -9.9304,  0.0000], shape(HTT2(1:MAXSP_TABLE,1:2)))

  HTT2(1:MAXSP_TABLE,3:4) = reshape([real :: &
       &-9.1437,-13.3096, -9.9304, -9.6402,-11.7015,&
       &-10.4749, -7.6241,-14.2828,  0.0000, -9.9191,&
       &0.0000, -9.6402,-12.1890,  0.0000,  0.0000,&
       &0.0000,  0.0000,  0.0000,  0.0000,  0.0000,&
       &0.0000,  0.0000,  0.0000,  0.0000,  0.0000,&
       &0.0000,  0.0000,  0.0000,  0.0000,  0.0000,&
       &0.0000, -9.9304,  0.0000,&

       &-9.1437,-13.3096,-12.7011,-11.4936,-11.7015,&
       &-13.1891, -7.6241,-14.2828,  0.0000, -9.9191,&
       &0.0000,-11.4936,-13.2189,  0.0000,  0.0000,&
       &0.0000,  0.0000,  0.0000,  0.0000,  0.0000,&
       &0.0000,  0.0000,  0.0000,  0.0000,  0.0000,&
       &0.0000,  0.0000,  0.0000,  0.0000,  0.0000,&
       &0.0000,-12.7011,  0.0000], shape(HTT2(1:MAXSP_TABLE,3:4)))

  HTT2(1:MAXSP_TABLE,5:6) = reshape([real :: &
       &-9.1437,-13.3096,-12.7011,-11.4936,-11.7015,&
       &-13.1891, -7.6241,-14.2828,  0.0000, -9.9191,&
       &0.0000,-11.4936,-13.2189,  0.0000,  0.0000,&
       &0.0000,  0.0000,  0.0000,  0.0000,  0.0000,&
       &0.0000,  0.0000,  0.0000,  0.0000,  0.0000,&
       &0.0000,  0.0000,  0.0000,  0.0000,  0.0000,&
       &0.0000,-12.7011,  0.0000,&

       &-9.1437,-13.3096,-12.7011,-11.4936,-11.7015,&
       &-13.1891, -7.6241,-14.2828,  0.0000, -9.9191,&
       &0.0000,-11.4936,-13.2189,  0.0000,  0.0000,&
       &0.0000,  0.0000,  0.0000,  0.0000,  0.0000,&
       &0.0000,  0.0000,  0.0000,  0.0000,  0.0000,&
       &0.0000,  0.0000,  0.0000,  0.0000,  0.0000,&
       &0.0000,-12.7011,  0.0000], shape(HTT2(1:MAXSP_TABLE,5:6)))

  HTT2(1:MAXSP_TABLE,7:8) = reshape([real :: &
       &-10.2263,-13.3096,-12.0763,-11.4936,-11.7015,&
       &-13.1891, -8.7243,-14.2828,  0.0000, -9.9229,&
       &0.0000,-11.4936,-13.6008,  0.0000,  0.0000,&
       &0.0000,  0.0000,  0.0000,  0.0000,  0.0000,&
       &0.0000,  0.0000,  0.0000,  0.0000,  0.0000,&
       &0.0000,  0.0000,  0.0000,  0.0000,  0.0000,&
       &0.0000,-12.0763,  0.0000,&

       &-10.2263,-13.3096,-12.0763,-10.8669,-11.7015,&
       &-13.1891, -8.7243,-14.2828,  0.0000, -9.9229,&
       &0.0000,-10.8669,-13.6008,  0.0000,  0.0000,&
       &0.0000,  0.0000,  0.0000,  0.0000,  0.0000,&
       &0.0000,  0.0000,  0.0000,  0.0000,  0.0000,&
       &0.0000,  0.0000,  0.0000,  0.0000,  0.0000,&
       &0.0000,-12.0763,  0.0000], shape(HTT2(1:MAXSP_TABLE,7:8)))

  HTT2(1:MAXSP_TABLE,9:9) = reshape([real :: &
       &-10.2263,-13.3096,-12.0763,-10.8669,-11.7015,&
       &-13.1891, -8.7243,-14.2828,  0.0000, -9.9229,&
       &0.0000,-10.8669,-13.6008,  0.0000,  0.0000,&
       &0.0000,  0.0000,  0.0000,  0.0000,  0.0000,&
       &0.0000,  0.0000,  0.0000,  0.0000,  0.0000,&
       &0.0000,  0.0000,  0.0000,  0.0000,  0.0000,&
       &0.0000,-12.0763,  0.0000], shape(HTT2(1:MAXSP_TABLE,9:9)))

  REGNBK = 2.999

  S0 = 55329D0
  SS = 55329.

  LSCRN = .false.
  JOSCRN = 6

  JOSUME = 13

  KOLIST = 27
  FSTOPEN = .false.

end subroutine BLKDAT_SO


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
!     BINDIMPL_SO RUNS FIRST: IT BINDS THE VARIANT'S EQUATION AND FIRE
!     IMPLEMENTATIONS TO THEIR DISPATCHERS (MOD12 + SP10, SP11 + MOD14).

subroutine BLKINIT() bind(C, name='fvsBlockDataInit')
  use BINDIMPL_SO_MOD, only: BINDIMPL_SO
  use CUBRDS_SO_MOD, only: CUBRDS_SO
  use FMCBLK_SO_MOD, only: FMCBLK_SO
  use RDBLK1SO_MOD, only: RDBLK1_SO
  use ESBLKD_STRP_MOD, only: ESBLKD_STRP
  implicit none

  ! Check the native initializer without changing its external linkage.
  interface
    subroutine BLKDAT_SO()
    end subroutine BLKDAT_SO
  end interface

  logical, save :: LDONE = .false.

  if (LDONE) return
  LDONE = .true.
  call BINDIMPL_SO
  call BLKDAT_SO
  call CUBRDS_SO
  call FMCBLK_SO
  call RDBLK1_SO
  call ESBLKD_STRP
end subroutine BLKINIT