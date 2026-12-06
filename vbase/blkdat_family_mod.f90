!================================================!
!   Initialize model coefficients and defaults   !
!================================================!
! Provenance (USFS FVS c2105365):
!   BLKDAT_AK ak/blkdat.f AK | ak/blkdat_ak.f90
!   BLKDAT_BM bm/blkdat.f BM | bm/blkdat_bm.f90
!   BLKDAT_CA ca/blkdat.f CA | ca/blkdat_ca.f90
!   BLKDAT_BC canada/bc/blkdat.f BC | canada/bc/blkdat_bc.f90
!   BLKDAT_ON canada/on/blkdat.f ON | canada/on/blkdat_on.f90
!   BLKDAT_CI ci/blkdat.f CI | ci/blkdat_ci.f90
!   BLKDAT_CS cs/blkdat.f CS | cs/blkdat_cs.f90
!   BLKDAT_EC ec/blkdat.f EC | ec/blkdat_ec.f90
!   BLKDAT_EM em/blkdat.f EM | em/blkdat_em.f90
!   BLKDAT_IE ie/blkdat.f IE | ie/blkdat_ie.f90
!   BLKDAT_KT kt/blkdat.f KT | kt/blkdat_kt.f90
!   BLKDAT_LS ls/blkdat.f LS | ls/blkdat_ls.f90
!   BLKDAT_NC nc/blkdat.f NC | nc/blkdat_nc.f90
!   BLKDAT_NE ne/blkdat.f NE | ne/blkdat_ne.f90
!   BLKDAT_OC oc/blkdat.f OC | oc/blkdat_oc.f90
!   BLKDAT_OP op/blkdat.f OP | op/blkdat_op.f90
!   BLKDAT_PN pn/blkdat.f PN | pn/blkdat_pn.f90
!   BLKDAT_SN sn/blkdat.f SN | sn/blkdat_sn.f90
!   BLKDAT_SO so/blkdat.f SO | so/blkdat_so.f90
!   BLKDAT_TT tt/blkdat.f TT | tt/blkdat_tt.f90
!   BLKDAT_UT ut/blkdat.f UT | ut/blkdat_ut.f90
!   BLKDAT_WC wc/blkdat.f WC | wc/blkdat_wc.f90
!   BLKDAT_WS ws/blkdat.f WS | ws/blkdat_ws.f90
! These tables initialize the same native array sections as the original
! block data. A call still occurs once at the start of each BLKINIT.
module BLKDAT_FAMILY_MOD
  use BCPLOT_MOD, only: LV2HTCP
  use BRATIO_KT_MOD, only: KT_BARK_RATIO
  use CICOM_MOD, only: ICITYP
  use COEFFS_MOD, only: BKRAT, COR2, HT1, HT2, SIGMAR
  use CONTRL_MOD, only: ICCODE, IREAD, IRECNT, ISTDAT, JOLIST, JOSTND, JOSUM, JOTREE, RCOR2, TREFMT, YR
  use ECON_MOD, only: JOSUME
  use ESCOMN_MOD, only: BNORML, DBHMID, HHTMAX, IFORCD, IFORST, ISPSPE, OCURFT, OCURHT, OCURNF, XMIN
  use FVSSTD_STATE_MOD, only: FSTOPEN, KOLIST
  use GGCOM_MOD, only: BREAK
  use HTCAL_MOD, only: HCOR2
  use KOTCOM_MOD, only: KOTHAB
  use NATIVE_EXTENTS_MOD, only: MAXSP_AK, MAXSP_BC, MAXSP_BM, MAXSP_CA, MAXSP_CI, MAXSP_CS, MAXSP_EC,&
       &MAXSP_EM, MAXSP_IE, MAXSP_KT, MAXSP_LS, MAXSP_NC, MAXSP_NE, MAXSP_OC, MAXSP_ON, MAXSP_OP, MAXSP_PN,&
       &MAXSP_SN, MAXSP_SO, MAXSP_TT, MAXSP_UT, MAXSP_WC, MAXSP_WS, MXFRCDS_AK, MXFRCDS_BC, MXFRCDS_BM,&
       &MXFRCDS_CA, MXFRCDS_CI, MXFRCDS_CS, MXFRCDS_EC, MXFRCDS_EM, MXFRCDS_IE, MXFRCDS_KT, MXFRCDS_LS,&
       &MXFRCDS_NC, MXFRCDS_NE, MXFRCDS_OC, MXFRCDS_ON, MXFRCDS_OP, MXFRCDS_PN, MXFRCDS_SN, MXFRCDS_SO,&
       &MXFRCDS_TT, MXFRCDS_UT, MXFRCDS_WC, MXFRCDS_WS, NSPSPE_AK, NSPSPE_BC, NSPSPE_BM, NSPSPE_CA, NSPSPE_CI,&
       &NSPSPE_CS, NSPSPE_EC, NSPSPE_EM, NSPSPE_IE, NSPSPE_KT, NSPSPE_LS, NSPSPE_NC, NSPSPE_NE, NSPSPE_OC,&
       &NSPSPE_ON, NSPSPE_OP, NSPSPE_PN, NSPSPE_SN, NSPSPE_SO, NSPSPE_TT, NSPSPE_UT, NSPSPE_WC, NSPSPE_WS
  use NATIVE_SPECIES_MOD, only: ALPHA_AK, ALPHA_BC, ALPHA_BM, ALPHA_CA, ALPHA_CI, ALPHA_CS, ALPHA_EC,&
       &ALPHA_EM, ALPHA_IE, ALPHA_KT, ALPHA_LS, ALPHA_NC, ALPHA_NE, ALPHA_OC, ALPHA_ON, ALPHA_OP, ALPHA_PN,&
       &ALPHA_SN, ALPHA_SO, ALPHA_TT, ALPHA_UT, ALPHA_WC, ALPHA_WS, FIA_AK, FIA_BC, FIA_BM, FIA_CA, FIA_CI,&
       &FIA_CS, FIA_EC, FIA_EM, FIA_IE, FIA_KT, FIA_LS, FIA_NC, FIA_NE, FIA_OC, FIA_ON, FIA_OP, FIA_PN,&
       &FIA_SN, FIA_SO, FIA_TT, FIA_UT, FIA_WC, FIA_WS, PLANTS_AK, PLANTS_BC, PLANTS_BM, PLANTS_CA, PLANTS_CI,&
       &PLANTS_CS, PLANTS_EC, PLANTS_EM, PLANTS_IE, PLANTS_KT, PLANTS_LS, PLANTS_NC, PLANTS_NE, PLANTS_OC,&
       &PLANTS_ON, PLANTS_OP, PLANTS_PN, PLANTS_SN, PLANTS_SO, PLANTS_TT, PLANTS_UT, PLANTS_WC, PLANTS_WS
  use PDEN_MOD, only: REGNBK
  use PLOT_MOD, only: FIAJSP, JSP, JTYPE, NSP, PLNJSP
  use RANN_MOD, only: S0, SS
  use SCREEN_MOD, only: JOSCRN, LSCRN
  use VARCOM_MOD, only: B0ACCF, B0ASTD, B0BCCF, B1ACCF, B1BCCF, B1BSTD, HTT1, HTT11, HTT12, HTT13, HTT2
  implicit none
  private
  public :: BLKDAT_FAMILY

  include 'PRGPRM.f90'

  integer, parameter :: INPUT_FORMAT_FIRST = 0
  integer, parameter :: BARK_CORRECTIONS_FIRST = 1
  integer, parameter :: BARK_AFTER_CORRECTIONS = 2
  integer, parameter :: ARCHIVE_FIRST = 3
  integer, parameter :: HABITAT_FIRST = 4
  integer, parameter :: RECORDS_FIRST = 0
  integer, parameter :: FORMAT_AFTER_CORRECTIONS = 1
  integer, parameter :: FORMAT_AFTER_BARK = 2
  integer, parameter :: HEIGHT_FIRST = 0
  integer, parameter :: HEIGHT_LATER = 1
  integer, parameter :: SPROUTS_BEFORE_HEIGHT = 2
  integer, parameter :: NORMAL_SPROUT_FORESTS = 0
  integer, parameter :: SPROUT_NORMAL_HEIGHT_FORESTS = 1
  integer, parameter :: NORMAL_FORESTS = 2
  integer, parameter :: NORMAL_FORESTS_SPROUT = 3
  integer, parameter :: HEIGHT_AK = 0
  integer, parameter :: HEIGHT_BASE = 1
  integer, parameter :: HEIGHT_SITE_DUMMY = 2
  integer, parameter :: HEIGHT_EASTERN = 3
  integer, parameter :: HEIGHT_CI = 4
  integer, parameter :: HEIGHT_EM = 5
  integer, parameter :: HEIGHT_RESIDUAL_ONLY = 6
  integer, parameter :: HEIGHT_SO = 7
  integer, parameter :: HEIGHT_TT = 8
  integer, parameter :: HEIGHT_UT = 9

  type :: BLKDAT_DEFAULTS
     real :: REGNBK = 2.999
     character(len=160) :: TREFMT = '(I4,T1,I7,F6.0,I1,A3,F4.1,F3.1,2F3.0,F4.1,I1,3(I2,I2),2I1,I2,2I3,2I1,F3.0)'
     real :: YR = 10.0
     integer :: INITIAL_DEFAULTS = BARK_CORRECTIONS_FIRST
     integer :: FORMAT_AND_RECORDS = FORMAT_AFTER_CORRECTIONS
     logical :: RESET_RECORDS_AFTER_CYCLE = .true.
     logical :: SET_LATE_CORRECTIONS = .false.
     integer :: HEIGHT_BEFORE_DBH = HEIGHT_LATER
     integer :: NORMAL_AND_FORESTS = SPROUT_NORMAL_HEIGHT_FORESTS
     logical :: SET_FOREST_TYPE_REGEN = .false.
     logical :: SET_EARLY_SPECIES_NAMES = .false.
     integer :: HEIGHT_AND_SITE = HEIGHT_SITE_DUMMY
  end type BLKDAT_DEFAULTS

  type(BLKDAT_DEFAULTS), parameter :: DEFAULTS_AK = BLKDAT_DEFAULTS(REGNBK=1.000,&
       &INITIAL_DEFAULTS=INPUT_FORMAT_FIRST, FORMAT_AND_RECORDS=RECORDS_FIRST,&
       &RESET_RECORDS_AFTER_CYCLE=.false., SET_LATE_CORRECTIONS=.true., HEIGHT_BEFORE_DBH=HEIGHT_FIRST,&
       &NORMAL_AND_FORESTS=NORMAL_SPROUT_FORESTS, SET_FOREST_TYPE_REGEN=.true., HEIGHT_AND_SITE=HEIGHT_AK)

  type(BLKDAT_DEFAULTS), parameter :: DEFAULTS_BC = BLKDAT_DEFAULTS(&
       &TREFMT='(I4,T1,I7,F6.0,I1,A3,F5.1,F4.1,2F5.1,F5.1,I1,3(I2,I2),2I1,I2,2I3,2I1,F3.0)',&
       &INITIAL_DEFAULTS=ARCHIVE_FIRST, HEIGHT_AND_SITE=HEIGHT_BASE)

  type(BLKDAT_DEFAULTS), parameter :: DEFAULTS_BM = BLKDAT_DEFAULTS(HEIGHT_AND_SITE=HEIGHT_BASE)

  type(BLKDAT_DEFAULTS), parameter :: DEFAULTS_CA = BLKDAT_DEFAULTS(INITIAL_DEFAULTS=BARK_AFTER_CORRECTIONS,&
       &FORMAT_AND_RECORDS=FORMAT_AFTER_BARK, HEIGHT_BEFORE_DBH=SPROUTS_BEFORE_HEIGHT,&
       &NORMAL_AND_FORESTS=NORMAL_FORESTS)

  type(BLKDAT_DEFAULTS), parameter :: DEFAULTS_CI = BLKDAT_DEFAULTS(HEIGHT_AND_SITE=HEIGHT_CI)

  type(BLKDAT_DEFAULTS), parameter :: DEFAULTS_CS = BLKDAT_DEFAULTS(HEIGHT_BEFORE_DBH=HEIGHT_FIRST,&
       &NORMAL_AND_FORESTS=NORMAL_FORESTS_SPROUT, HEIGHT_AND_SITE=HEIGHT_EASTERN)

  type(BLKDAT_DEFAULTS), parameter :: DEFAULTS_EC = BLKDAT_DEFAULTS()

  type(BLKDAT_DEFAULTS), parameter :: DEFAULTS_EM = BLKDAT_DEFAULTS(HEIGHT_AND_SITE=HEIGHT_EM)

  type(BLKDAT_DEFAULTS), parameter :: DEFAULTS_IE = BLKDAT_DEFAULTS(HEIGHT_AND_SITE=HEIGHT_BASE)

  type(BLKDAT_DEFAULTS), parameter :: DEFAULTS_KT = BLKDAT_DEFAULTS(INITIAL_DEFAULTS=HABITAT_FIRST,&
       &HEIGHT_AND_SITE=HEIGHT_BASE)

  type(BLKDAT_DEFAULTS), parameter :: DEFAULTS_LS = BLKDAT_DEFAULTS(&
       &TREFMT='(I4,T1,I7,F6.0,I1,A3,F4.1,F3.1,2F3.0,F4.1,I1,3(I2,I2),2I1,I2,    2I3,2I1,F3.0)',&
       &HEIGHT_BEFORE_DBH=HEIGHT_FIRST, NORMAL_AND_FORESTS=NORMAL_FORESTS_SPROUT,&
       &HEIGHT_AND_SITE=HEIGHT_EASTERN)

  type(BLKDAT_DEFAULTS), parameter :: DEFAULTS_NC = BLKDAT_DEFAULTS(YR=5.0,&
       &INITIAL_DEFAULTS=BARK_AFTER_CORRECTIONS, FORMAT_AND_RECORDS=FORMAT_AFTER_BARK,&
       &HEIGHT_AND_SITE=HEIGHT_BASE)

  type(BLKDAT_DEFAULTS), parameter :: DEFAULTS_NE = BLKDAT_DEFAULTS(HEIGHT_BEFORE_DBH=HEIGHT_FIRST,&
       &NORMAL_AND_FORESTS=NORMAL_FORESTS_SPROUT, HEIGHT_AND_SITE=HEIGHT_RESIDUAL_ONLY)

  type(BLKDAT_DEFAULTS), parameter :: DEFAULTS_OC = BLKDAT_DEFAULTS(YR=5.0,&
       &INITIAL_DEFAULTS=BARK_AFTER_CORRECTIONS, FORMAT_AND_RECORDS=FORMAT_AFTER_BARK,&
       &HEIGHT_BEFORE_DBH=SPROUTS_BEFORE_HEIGHT, NORMAL_AND_FORESTS=NORMAL_FORESTS)

  type(BLKDAT_DEFAULTS), parameter :: DEFAULTS_ON = BLKDAT_DEFAULTS(&
       &TREFMT='(I4,T1,I7,F6.0,I1,A3,F5.1,F4.1,2F5.1,F5.1,I1,3(I2,I2),2I1,I2,    2I3,2I1,F3.0)',&
       &HEIGHT_BEFORE_DBH=HEIGHT_FIRST, NORMAL_AND_FORESTS=NORMAL_FORESTS_SPROUT,&
       &HEIGHT_AND_SITE=HEIGHT_EASTERN)

  type(BLKDAT_DEFAULTS), parameter :: DEFAULTS_OP = BLKDAT_DEFAULTS(YR=5.0,&
       &INITIAL_DEFAULTS=BARK_AFTER_CORRECTIONS, FORMAT_AND_RECORDS=FORMAT_AFTER_BARK,&
       &HEIGHT_BEFORE_DBH=SPROUTS_BEFORE_HEIGHT, NORMAL_AND_FORESTS=NORMAL_FORESTS)

  type(BLKDAT_DEFAULTS), parameter :: DEFAULTS_PN = BLKDAT_DEFAULTS(INITIAL_DEFAULTS=BARK_AFTER_CORRECTIONS,&
       &FORMAT_AND_RECORDS=FORMAT_AFTER_BARK, HEIGHT_BEFORE_DBH=SPROUTS_BEFORE_HEIGHT,&
       &NORMAL_AND_FORESTS=NORMAL_FORESTS)

  type(BLKDAT_DEFAULTS), parameter :: DEFAULTS_SN = BLKDAT_DEFAULTS(YR=5.0,&
       &INITIAL_DEFAULTS=BARK_AFTER_CORRECTIONS, FORMAT_AND_RECORDS=FORMAT_AFTER_BARK,&
       &HEIGHT_AND_SITE=HEIGHT_RESIDUAL_ONLY)

  type(BLKDAT_DEFAULTS), parameter :: DEFAULTS_SO = BLKDAT_DEFAULTS(HEIGHT_AND_SITE=HEIGHT_SO)

  type(BLKDAT_DEFAULTS), parameter :: DEFAULTS_TT = BLKDAT_DEFAULTS(HEIGHT_AND_SITE=HEIGHT_TT)

  type(BLKDAT_DEFAULTS), parameter :: DEFAULTS_UT = BLKDAT_DEFAULTS(INITIAL_DEFAULTS=BARK_AFTER_CORRECTIONS,&
       &FORMAT_AND_RECORDS=FORMAT_AFTER_BARK, SET_EARLY_SPECIES_NAMES=.true., HEIGHT_AND_SITE=HEIGHT_UT)

  type(BLKDAT_DEFAULTS), parameter :: DEFAULTS_WC = BLKDAT_DEFAULTS(INITIAL_DEFAULTS=BARK_AFTER_CORRECTIONS,&
       &FORMAT_AND_RECORDS=FORMAT_AFTER_BARK, HEIGHT_BEFORE_DBH=SPROUTS_BEFORE_HEIGHT,&
       &NORMAL_AND_FORESTS=NORMAL_FORESTS)

  type(BLKDAT_DEFAULTS), parameter :: DEFAULTS_WS = BLKDAT_DEFAULTS(HEIGHT_AND_SITE=HEIGHT_EASTERN)

  ! AK: native initialization tables.

  !  DATA STATEMENTS FOR COMMON CONTRL VARIABLES

  real, parameter :: BLKDAT_RCOR2_AK(MAXSP) = [real :: &
       &spread(1.0,1,(MAXSP))]


  !  DATA STATEMENTS FOR COMMON COEFFS VARIABLES

  real, parameter :: BLKDAT_BKRAT_AK(MAXSP) = [real :: &
       &spread(0.,1,(MAXSP))]

  real, parameter :: BLKDAT_COR2_AK(MAXSP) = [real :: &
       &spread(1.,1,(MAXSP))]


  !  DATA STATEMENTS FOR COMMON HTCAL VARIABLES

  real, parameter :: BLKDAT_HCOR2_AK(MAXSP) = [real :: &
       &spread(1.,1,(MAXSP))]


  !  DATA STATEMENTS FOR COMMON ESCOMN VARIABLES

  real, parameter :: BLKDAT_XMIN_AK(MAXSP_AK) = [real :: &
       &1.00,0.50,0.50,0.50,0.50,0.50,0.50,0.50,1.00,0.50, &
       & 0.50,0.50,0.50,1.00,1.00,1.00,1.00,1.00,1.00,1.00, &
       & 1.00,1.00,1.00]

  real, parameter :: BLKDAT_HHTMAX_AK(MAXSP_AK) = [real :: &
       &20.0,20.0,12.0,13.0,13.0,13.0,13.0,20.0,9.0,15.0, &
       & 19.0,10.0,13.0,7.6,30.0,20.0,20.0,16.9,18.0,16.9,7.6,11.0,7.6]

  real, parameter :: BLKDAT_DBHMID_AK(NDBHCL) = [real :: &
       &1.0,3.0,5.0,7.0,9.0,12.0,16.0,20.0,24.0,28.0]

  real, parameter :: BLKDAT_BNORML_AK(20) = [real :: &
       &spread(1.0,1,3),1.046,1.093,1.139,1.186,1.232, &
       & 1.278,1.325,1.371,1.418,1.464,1.510,1.557,1.603,1.649,1.696, &
       & 1.742,1.789]


  !  REGENERATION MODELING NEEDS
  !  SPROUTING SPECIES INDEX LIST
  integer, parameter :: BLKDAT_ISPSPE_AK(NSPSPE_AK) = [integer :: &
       &14,15,16,17,18,19,20,21,22]


  !  FULL ESTABLISHMENT MODEL VARIABLES

  integer, parameter :: BLKDAT_IFORCD_AK(MXFRCDS_AK) = [integer :: &
       &spread(0,1,(MXFRCDS_AK))]

  integer, parameter :: BLKDAT_IFORST_AK(MXFRCDS_AK) = [integer :: &
       &spread(0,1,(MXFRCDS_AK))]


  !    OCURHT SETS SPECIES OCCURANCE BY HABITAT TYPE GROUP (0-NO, 1-YES)
  !    OCURHT DIMENSIONED (16,MAXSP)

  real, parameter :: BLKDAT_OCURHT_AK(16,MAXSP_AK) = reshape([real :: &
       &spread(0.0,1,(16)*(MAXSP_AK))], [16,MAXSP_AK])


  !    OCURNF SETS SPECIES OCCURANCE BY LOCATION (0-NO, 1-YES)
  !    OCURNF DIMENSIONED (20,MAXSP)

  real, parameter :: BLKDAT_OCURNF_AK(20,MAXSP_AK) = reshape([real :: &
       &spread(0.0,1,(20)*(MAXSP_AK))], [20,MAXSP_AK])


  !    OCURFT SETS SPECIES OCCURANCE BY FOREST TYPE (0-NO, 1-YES)
  !    OCURFT DIMENSIONED (MAXSP (23),FOREST TYPE (14))

  real, parameter :: BLKDAT_OCURFT_AK(MAXSP_AK,14) = reshape([real :: &
!    &  SF,  AF,  YC,  TA,  WS,  LS,  BE,  SS,  LP,  RC,  WH,  MH,  OS,
       !    &  AD,  RA,  PB,  AB,  BA,  AS,  CW,  WI,  SU,  OH
       & 0.0, 0.0, 0.0, 1.0, 1.0, 0.0, 1.0, 0.0, 0.0, 0.0, 0.0, 1.0, 0.0, & ! 122 WHITE SPRUCE
       & 0.0, 0.0, 1.0, 0.0, 1.0, 1.0, 0.0, 0.0, 0.0, 0.0, &

       & 0.0, 0.0, 0.0, 1.0, 1.0, 0.0, 1.0, 0.0, 0.0, 0.0, 0.0, 0.0, 0.0, & ! 125 BLACK SPRUCE
       & 0.0, 0.0, 1.0, 0.0, 1.0, 1.0, 0.0, 0.0, 0.0, 0.0, &

       & 0.0, 0.0, 1.0, 0.0, 1.0, 0.0, 0.0, 1.0, 1.0, 0.0, 1.0, 1.0, 0.0, & ! 270 MOUNTAIN HEMLOCK
       & 0.0, 0.0, 0.0, 0.0, 0.0, 0.0, 0.0, 0.0, 0.0, 0.0, &

       & 0.0, 0.0, 1.0, 0.0, 0.0, 0.0, 0.0, 1.0, 1.0, 1.0, 1.0, 1.0, 0.0, & ! 271 ALASKA CEDAR
       & 0.0, 1.0, 0.0, 0.0, 0.0, 0.0, 0.0, 0.0, 0.0, 0.0, &

       & 0.0, 0.0, 1.0, 0.0, 0.0, 0.0, 0.0, 1.0, 1.0, 1.0, 1.0, 1.0, 0.0, & ! 281 LODGEPOLE PINE
       & 0.0, 1.0, 0.0, 0.0, 0.0, 0.0, 0.0, 0.0, 0.0, 0.0, &

       & 0.0, 0.0, 1.0, 0.0, 0.0, 0.0, 0.0, 1.0, 1.0, 1.0, 1.0, 1.0, 0.0, & ! 301 WESTERN HEMLOCK
       & 0.0, 1.0, 0.0, 0.0, 0.0, 0.0, 0.0, 0.0, 0.0, 0.0, &

       & 0.0, 0.0, 1.0, 0.0, 0.0, 0.0, 0.0, 1.0, 1.0, 1.0, 1.0, 1.0, 0.0, & ! 304 WESTERN REDCEDAR
       & 0.0, 1.0, 0.0, 0.0, 0.0, 0.0, 0.0, 0.0, 0.0, 0.0, &

       & 0.0, 0.0, 1.0, 0.0, 0.0, 0.0, 0.0, 1.0, 0.0, 1.0, 1.0, 1.0, 0.0, & ! 305 SITKA SPRUCE
       & 0.0, 1.0, 0.0, 0.0, 0.0, 0.0, 0.0, 0.0, 0.0, 0.0, &

       & 0.0, 0.0, 0.0, 0.0, 1.0, 0.0, 1.0, 1.0, 0.0, 0.0, 1.0, 0.0, 0.0, & ! 703 COTTONWOOD
       & 0.0, 0.0, 1.0, 0.0, 0.0, 0.0, 1.0, 0.0, 0.0, 0.0, &

       & 0.0, 0.0, 0.0, 1.0, 1.0, 0.0, 1.0, 0.0, 0.0, 0.0, 0.0, 0.0, 0.0, & ! 901 ASPEN
       & 0.0, 0.0, 1.0, 0.0, 1.0, 1.0, 0.0, 0.0, 0.0, 0.0, &

       & 0.0, 0.0, 0.0, 1.0, 1.0, 0.0, 1.0, 1.0, 0.0, 0.0, 0.0, 1.0, 0.0, & ! 902 PAPER BIRCH
       & 0.0, 0.0, 1.0, 0.0, 1.0, 1.0, 0.0, 0.0, 0.0, 0.0, &

       & 0.0, 0.0, 0.0, 1.0, 1.0, 0.0, 1.0, 0.0, 0.0, 0.0, 0.0, 1.0, 0.0, & ! 904 BALSAM POPLAR (MAPPED TO WHITE SPRUCE)
       & 0.0, 0.0, 1.0, 0.0, 1.0, 1.0, 0.0, 0.0, 0.0, 0.0, &

       & 0.0, 0.0, 0.0, 0.0, 0.0, 0.0, 0.0, 1.0, 0.0, 0.0, 1.0, 0.0, 0.0, & ! 911 RED ALDER
       & 0.0, 1.0, 0.0, 0.0, 0.0, 0.0, 0.0, 0.0, 0.0, 0.0, &

       & 0.0, 0.0, 0.0, 0.0, 0.0, 0.0, 0.0, 0.0, 0.0, 0.0, 0.0, 0.0, 0.0, & ! OTHER F.T.
       & 0.0, 0.0, 0.0, 0.0, 0.0, 0.0, 0.0, 0.0, 0.0, 0.0], [MAXSP_AK,14])

  integer, parameter :: BLKDAT_JTYPE_AK(122) = [integer :: &
       &130,170,250,260,280,290,310,320,330,420, &
       & 470,510,520,530,540,550,570,610,620,640, &
       & 660,670,680,690,710,720,730,830,850,999,spread(0,1,92)]

  character(len=4), parameter :: BLKDAT_NSP_AK(MAXSP_AK,3) = reshape([character(len=4) :: &
       & 'SF1', 'AF1', 'YC1', 'TA1', 'WS1', 'LS1', 'BE1', 'SS1', &
       & 'LP1', 'RC1', 'WH1', 'MH1', 'OS1', 'AD1', 'RA1', 'PB1', &
       & 'AB1', 'BA1', 'AS1', 'CW1', 'WI1', 'SU1', 'OH1', &
       & 'SF2', 'AF2', 'YC2', 'TA2', 'WS2', 'LS2', 'BE2', 'SS2', &
       & 'LP2', 'RC2', 'WH2', 'MH2', 'OS2', 'AD2', 'RA2', 'PB2', &
       & 'AB2', 'BA2', 'AS2', 'CW2', 'WI2', 'SU2', 'OH2', &
       & 'SF3', 'AF3', 'YC3', 'TA3', 'WS3', 'LS3', 'BE3', 'SS3', &
       & 'LP3', 'RC3', 'WH3', 'MH3', 'OS3', 'AD3', 'RA3', 'PB3', &
       & 'AB3', 'BA3', 'AS3', 'CW3', 'WI3', 'SU3', 'OH3'], [MAXSP_AK,3])


  !  DATA STATEMENTS FOR COMMON COEFFS VARIABLES

  !      INTERCEPT COEFFICIENTS FOR WYKOFF HT-DBH FORM

  real, parameter :: BLKDAT_HT1_AK(MAXSP_AK) = [real :: &
       & 5.047089, 5.047089, 4.683932, 4.350320,  4.633182, &
       & 4.633182, 4.350320, 5.047089, 4.513771, 4.716522, &
       & 5.007972, 4.701229, 4.633182, 4.622461, 4.542755, &
       & 4.393426, 4.393426, 4.622461, 4.479633, 4.622461, &
       & 4.622461, 4.622461, 4.622461]


  !      SLOPE COEFFICIENTS FOR WYKOFF HT-DBH FORM

  real, parameter :: BLKDAT_HT2_AK(MAXSP_AK) = [real :: &
       & -12.629014, -12.629014, -10.690737, -5.776563,  -6.81926, &
       & -6.81926,   -5.776563,  -12.629014, -10.853785, -11.426736, &
       & -12.085418, -12.133655, -6.81926,   -6.696442,  -6.654068, &
       & -3.968868,  -3.968868, -6.696442,   -5.03023,   -6.696442, &
       & -6.696442,  -6.696442,  -6.696442]


  !  RESIDUAL ERROR ESTIMATES OF GROWTH MEASUREMENTS USED FOR CALIBRATION.
  !  CALCULATED VALUES WERE MULTIPLIED BY .75 TO ACCOUNT FOR FIELD
  !  MEASUREMENT ERROR. MARK CASTLE. 4/25/2020

  real, parameter :: BLKDAT_SIGMAR_AK(MAXSP_AK) = [real :: &
       & 0.5787,   0.5787,   0.52785,  0.616425, 0.715875, &
       & 0.715875, 0.616425, 0.5787,   0.45735,  0.510525, &
       & 0.530625, 0.519375, 0.715875, 0.61845,  0.58005, &
       & 0.746775, 0.746775, 0.61845,  0.641925, 0.61845, &
       & 0.61845,  0.61845,  0.61845]


  !  DATA STATEMENTS FOR COMMON VARCOM VARIABLES

  !   HTT1 AND HTT2, DIMENSIONED (MAXSP,9)
  !   NOT USED IN NEW AK VARIANT.
  !   MAY BE ABLE TO DELETE THESE INITIALIZE TO ZERO.

  real, parameter :: BLKDAT_HTT1_AK(MAXSP_AK,9) = reshape([real :: &
       &spread(0.0,1,(MAXSP_AK)*(9))], [MAXSP_AK,9])

  real, parameter :: BLKDAT_HTT2_AK(MAXSP_AK,9) = reshape([real :: &
       &spread(0.0,1,(MAXSP_AK)*(9))], [MAXSP_AK,9])


  !      ASYMPTOTE PARAMETER COEFFICIENTS FOR CHAPMAN RICHARDS HT-DBH FORM
  real, parameter :: BLKDAT_HTT11_AK(MAXSP_AK) = [real :: &
       & 173.578068, 173.578068, 118.005962,  68.53457,  115.991446, &
       & 115.991446,  68.534570, 173.578068,  71.730424, 105.741099, &
       & 141.210402, 108.158839, 115.991446, 115.115222, 131.581959, &
       & 59.019982,  59.019982, 115.115222,  69.442183, 115.115222, &
       & 115.115222, 115.115222, 115.115222]


  !      RATE PARAMTER COEFFICIENTS FOR CHAPMAN RICHARDS HT-DBH FORM
  real, parameter :: BLKDAT_HTT12_AK(MAXSP_AK) = [real :: &
       & -0.034704, -0.034704, -0.04487,  -0.149647, -0.068079, &
       & -0.068079, -0.149647, -0.034704, -0.096667, -0.051922, &
       & -0.054102, -0.054874, -0.068079, -0.04711,  -0.03474, &
       & -0.330044, -0.330044, -0.04711,  -0.181461, -0.04711, &
       & -0.04711,  -0.04711,  -0.04711]


  !      SHAPE PARAMTER COEFFICIENTS FOR CHAPMAN RICHARDS HT-DBH FORM
  real, parameter :: BLKDAT_HTT13_AK(MAXSP_AK) = [real :: &
       & 1.06697,  1.06697,  1.090783, 1.335243, 1.059224, &
       & 1.059224, 1.335243, 1.06697,  1.589409, 1.134463, &
       & 1.248358, 1.309823, 1.059224, 0.795143, 0.783043, &
       & 1.482009, 1.482009, 0.795143, 1.179203, 0.795143, &
       & 0.795143, 0.795143, 0.795143]

  ! BM: native initialization tables.

  ! Data statements
  !  SPECIES ORDER:
  !   1=WP,  2=WL,  3=DF,  4=GF,  5=MH,  6=WJ,  7=LP,  8=ES,
  !   9=AF, 10=PP, 11=WB, 12=LM, 13=PY, 14=YC, 15=AS, 16=CW,
  !  17=OS, 18=OH

  real, parameter :: BLKDAT_BKRAT_BM(MAXSP) = [real :: &
       &spread(0.,1,(MAXSP))]

  real, parameter :: BLKDAT_COR2_BM(MAXSP) = [real :: &
       &spread(1.,1,(MAXSP))]

  real, parameter :: BLKDAT_HCOR2_BM(MAXSP) = [real :: &
       &spread(1.,1,(MAXSP))]

  real, parameter :: BLKDAT_RCOR2_BM(MAXSP) = [real :: &
       &spread(1.0,1,(MAXSP))]


  !   COMMON STATEMENT FOR ESCOMN VARIABLE

  real, parameter :: BLKDAT_XMIN_BM(MAXSP_BM) = [real :: &
       &0.9, 1.7, 1.0, 1.0, 0.5, 0.5, 1.3, 0.5, 0.5, 1.0,&
       &1.0, 1.0, 1.0, 1.0, 6.0, 1.0, 1.0, 1.0]

  real, parameter :: BLKDAT_DBHMID_BM(NDBHCL) = [real :: &
       &1.0,3.0,5.0,7.0,9.0,12.0,16.0,20.0,24.0,28.0]

  integer, parameter :: BLKDAT_ISPSPE_BM(NSPSPE_BM) = [integer :: &
       &13,15,16]

  real, parameter :: BLKDAT_BNORML_BM(20) = [real :: &
       &spread(1.0,1,3),1.046,1.093,1.139,1.186,1.232,1.278,1.325,&
       &1.371,1.418,1.464,1.510,1.557,1.603,1.649,1.696,1.742,1.789]

  real, parameter :: BLKDAT_HHTMAX_BM(MAXSP_BM) = [real :: &
       &23., 27., 21., 21., 22., 6.0, 24., 18., 18., 17.,&
       &23., 9.0, 20., 20., 16., 20., 17., 20.]

  integer, parameter :: BLKDAT_IFORCD_BM(MXFRCDS_BM) = [integer :: &
       &103, 104, 105, 106, 621, 110, 113, 114, 116, 117,&
       &118, 109, 111, 112, 412, 402, 108, 102, 115,   0]

  integer, parameter :: BLKDAT_IFORST_BM(MXFRCDS_BM) = [integer :: &
       &3,   4,   5,   4,   7,  10,   4,  14,  16,  17,&
       &4,   9,  11,  12,  19,  20,  11,   9,  12,   4]


  !     OCURHT ZEROES OUT PROBABILITIES WHICH CANNOT OCCUR BY DEFINITION.
  !     DIMENSIONED AT (16,MAXSP) WHERE THE FIRST INDEX IS A HABITAT TYPE.
  !     NONE OF THE SPECIES IN THIS VARIANT HAVE NATURAL REGEN.

  real, parameter :: BLKDAT_OCURHT_BM(16,18) = reshape([real :: &
       &spread(0.0,1,16), spread(0.0,1,16), spread(0.0,1,16), spread(0.0,1,16), spread(0.0,1,16), spread(0.0,1,16),&
       &spread(0.0,1,16), spread(0.0,1,16),&
       &spread(0.0,1,16), spread(0.0,1,16), spread(0.0,1,16), spread(0.0,1,16), spread(0.0,1,16), spread(0.0,1,16),&
       &spread(0.0,1,16), spread(0.0,1,16),&
       &spread(0.0,1,16), spread(0.0,1,16)], [16,18])


  !     OCURNF ZEROES OUT PROBABILITIES ON NATIONAL FORESTS BY SPECIES.
  !     DIMENSIONED AT (20,MAXSP) WHERE THE FIRST INDEX IS A NATIONAL FOREST.
  !     NONE OF THE SPECIES IN THIS VARIANT HAVE NATURAL REGEN.

  real, parameter :: BLKDAT_OCURNF_BM(20,18) = reshape([real :: &
       &spread(0.0,1,20), spread(0.0,1,20), spread(0.0,1,20), spread(0.0,1,20), spread(0.0,1,20), spread(0.0,1,20),&
       &spread(0.0,1,20), spread(0.0,1,20),&
       &spread(0.0,1,20), spread(0.0,1,20), spread(0.0,1,20), spread(0.0,1,20), spread(0.0,1,20), spread(0.0,1,20),&
       &spread(0.0,1,20), spread(0.0,1,20),&
       &spread(0.0,1,20), spread(0.0,1,20)], [20,18])

  integer, parameter :: BLKDAT_JTYPE_BM(122) = [integer :: &
       &130,170,250,260,280,290,310,320,330,420,&
       &470,510,520,530,540,550,570,610,620,640,&
       &660,670,680,690,710,720,730,830,850,999,spread(0,1,92)]

  character(len=4), parameter :: BLKDAT_NSP_BM(MAXSP_BM,3) = reshape([character(len=4) :: &
       &'WP1','WL1','DF1','GF1','MH1','WJ1','LP1','ES1','AF1',&
       &'PP1','WB1','LM1','PY1','YC1','AS1','CW1','OS1','OH1',&
       &'WP2','WL2','DF2','GF2','MH2','WJ2','LP2','ES2','AF2',&
       &'PP2','WB2','LM2','PY2','YC2','AS2','CW2','OS2','OH2',&
       &'WP3','WL3','DF3','GF3','MH3','WJ3','LP3','ES3','AF3',&
       &'PP3','WB3','LM3','PY3','YC3','AS3','CW3','OS3','OH3'], [MAXSP_BM,3])


  !   COMMON STATEMENT FOR COEFFS VARIABLES

  real, parameter :: BLKDAT_HT1_BM(MAXSP_BM) = [real :: &
       &5.035,   5.043,   4.929,   4.874,   4.874,&
       &3.2000,   4.954,   5.035,   4.875,   4.993,&
       &4.1920,  4.1920,  5.1880,   5.143,  4.4421,&
       &5.1520,   4.993,  5.1520]

  real, parameter :: BLKDAT_HT2_BM(MAXSP_BM) = [real :: &
       &-10.674,  -9.123, -10.744, -10.405, -10.405,&
       &-5.0000,  -9.177, -10.674,  -9.568, -12.430,&
       &-5.1651, -5.1651,-13.8010, -13.497, -6.5405,&
       &-13.5760, -12.430,-13.5760]

  real, parameter :: BLKDAT_SIGMAR_BM(MAXSP_BM) = [real :: &
       &0.5670, 0.3383, 0.2580, 0.2548, 0.5571,&
       &0.34663, 0.2820, 0.3348, 0.3249, 0.2745,&
       &0.34663,0.46710, 0.4842, 0.3931,0.34663,&
       &0.5357, 0.2745, 0.5357]

  ! CA: native initialization tables.

  !     TYPE DECLARATIONS AND COMMON STATEMENT FOR CONTROL VARIABLES.

  real, parameter :: BLKDAT_COR2_CA(MAXSP_CA) = [real :: &
       &spread(1.,1,(MAXSP_CA))]

  real, parameter :: BLKDAT_HCOR2_CA(MAXSP_CA) = [real :: &
       &spread(1.,1,(MAXSP_CA))]

  real, parameter :: BLKDAT_RCOR2_CA(MAXSP_CA) = [real :: &
       &spread(1.0,1,(MAXSP_CA))]

  real, parameter :: BLKDAT_BKRAT_CA(MAXSP_CA) = [real :: &
       &spread(1.0,1,(MAXSP_CA))]


  !   COMMON STATEMENT FOR ESCOMN VARIABLE

  real, parameter :: BLKDAT_XMIN_CA(MAXSP_CA) = [real :: &
       &0.5, 0.5, 0.3, 0.8, 0.8, 0.8, 0.8, 0.3, 0.5, 1.2,&
       &1.0, 1.0, 1.0, 1.0, 1.0, 0.8, 0.8, 1.0, 0.8, 1.2,&
       &1.0, 0.5, 1.0, 0.3, 0.8, 1.0, 0.5, 1.0, 1.0, 0.8,&
       &1.0, 0.8, 1.0, 0.5, 0.8, 0.8, 0.5, 0.8, 0.5, 0.8,&
       &1.0, 0.5, 1.0, 1.2, 1.2, 1.0, 0.3, 0.5,0.75, 1.0]

  integer, parameter :: BLKDAT_ISPSPE_CA(NSPSPE_CA) = [integer :: &
       &24,26,27,28,29,30,31,32,33,34,&
       &35,36,37,38,39,40,41,42,43,44,&
       &45,46,47,48,50]

  real, parameter :: BLKDAT_HHTMAX_CA(MAXSP_CA) = [real :: &
       &spread(20.0,1,(MAXSP_CA))]

  real, parameter :: BLKDAT_DBHMID_CA(NDBHCL) = [real :: &
       &1.0,3.0,5.0,7.0,9.0,12.0,16.0,20.0,24.0,28.0]

  real, parameter :: BLKDAT_BNORML_CA(20) = [real :: &
       &spread(1.0,1,3),1.046,1.093,1.139,1.186,1.232,1.278,1.325,1.371,&
       &1.418,1.464,1.510,1.557,1.603,1.649,1.696,1.742,1.789]

  integer, parameter :: BLKDAT_IFORCD_CA(MXFRCDS_CA) = [integer :: &
       &0,  0,  0,  0,  0,  0,  0,  0,  0,  0,&
       &0,  0,  0,  0,  0,  0,  0,  0,  0,  0]

  integer, parameter :: BLKDAT_IFORST_CA(MXFRCDS_CA) = [integer :: &
       &0,  0,  0,  0,  0,  0,  0,  0,  0,  0,&
       &0,  0,  0,  0,  0,  0,  0,  0,  0,  0]


  !     OCURHT ZEROES OUT PROBABILITIES WHICH CANNOT OCCUR BY DEFINITION.

  real, parameter :: BLKDAT_OCURHT_CA(16,MAXSP_CA) = reshape([real :: &
       &spread(0.0,1,(16)*(MAXSP_CA))], [16,MAXSP_CA])


  !     OCURNF ZEROES OUT PROBABILITIES ON NATIONAL FORESTS BY SPECIES.

  real, parameter :: BLKDAT_OCURNF_CA(20,MAXSP_CA) = reshape([real :: &
       &spread(0.0,1,(20)*(MAXSP_CA))], [20,MAXSP_CA])

  integer, parameter :: BLKDAT_JTYPE_CA(122) = [integer :: &
       &130,170,250,260,280,290,310,320,330,420,&
       &470,510,520,530,540,550,570,610,620,640,&
       &660,670,680,690,710,720,730,830,850,999,spread(0,1,92)]

  character(len=4), parameter :: BLKDAT_NSP_CA(MAXSP_CA,3) = reshape([character(len=4) :: &
       &'PC1','IC1','RC1','WF1','RF1','SH1','DF1','WH1','MH1','WB1',&
       &'KP1','LP1','CP1','LM1','JP1','SP1','WP1','PP1','MP1','GP1',&
       &'WJ1','BR1','GS1','PY1','OS1','LO1','CY1','BL1','EO1','WO1',&
       &'BO1','VO1','IO1','BM1','BU1','RA1','MA1','GC1','DG1','FL1',&
       &'WN1','TO1','SY1','AS1','CW1','WI1','CN1','CL1','OH1','RW1',&
       &'PC2','IC2','RC2','WF2','RF2','SH2','DF2','WH2','MH2','WB2',&
       &'KP2','LP2','CP2','LM2','JP2','SP2','WP2','PP2','MP2','GP2',&
       &'WJ2','BR2','GS2','PY2','OS2','LO2','CY2','BL2','EO2','WO2',&
       &'BO2','VO2','IO2','BM2','BU2','RA2','MA2','GC2','DG2','FL2',&
       &'WN2','TO2','SY2','AS2','CW2','WI2','CN2','CL2','OH2','RW2',&
       &'PC3','IC3','RC3','WF3','RF3','SH3','DF3','WH3','MH3','WB3',&
       &'KP3','LP3','CP3','LM3','JP3','SP3','WP3','PP3','MP3','GP3',&
       &'WJ3','BR3','GS3','PY3','OS3','LO3','CY3','BL3','EO3','WO3',&
       &'BO3','VO3','IO3','BM3','BU3','RA3','MA3','GC3','DG3','FL3',&
       &'WN3','TO3','SY3','AS3','CW3','WI3','CN3','CL3','OH3','RW3'], [MAXSP_CA,3])


  !   COMMON STATEMENT FOR COEFFS VARIABLES

  !   HT1 AND HT2 ARE HEIGHT DUBBING COEFFICIENTS FOR TREES 5.0" DBH
  !   AND LARGER.

  real, parameter :: BLKDAT_HT1_CA(MAXSP_CA) = [real :: &
       &4.7874,   5.2052,   4.7874,   5.2180,   5.2973,   5.2973,&
       &5.3076,   4.7874,   4.7874,   4.7874,   4.6843,   4.8358,&
       &4.7874,   4.7874,   5.1419,   5.3371,   5.2649,   5.3820,&
       &4.7874,   4.6236,   4.7874,   4.7874,   5.3401,   4.7874,&
       &4.7874,   4.6618,   4.6618,   4.6618,   4.6618,   3.8314,&
       &4.4907,   4.6618,   4.6618,   4.6618,   4.6618,   4.6618,&
       &4.4809,   4.6618,   4.6618,   4.6618,   4.6618,   4.6618,&
       &4.6618,   4.6618,   4.6618,   4.6618,   4.6618,   4.6618,&
       &4.6618,   5.3401]

  real, parameter :: BLKDAT_HT2_CA(MAXSP_CA) = [real :: &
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

  real, parameter :: BLKDAT_SIGMAR_CA(MAXSP_CA) = [real :: &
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

  real, parameter :: BLKDAT_HTT1_CA(MAXSP_CA,9) = reshape([real :: &
       &spread(0.,1,(MAXSP_CA)*(9))], [MAXSP_CA,9])

  ! BC: native initialization tables.

  !     birch,aspen,cottonwood - from B. Snowdon: LS uses 0.94, 0.92, 0.93

  real, parameter :: BLKDAT_BKRAT_BC(MAXSP) = [real :: &
       &spread(0.,1,(MAXSP))]

  real, parameter :: BLKDAT_COR2_BC(MAXSP) = [real :: &
       &spread(1.,1,(MAXSP))]

  real, parameter :: BLKDAT_HCOR2_BC(MAXSP) = [real :: &
       &spread(1.,1,(MAXSP))]

  real, parameter :: BLKDAT_RCOR2_BC(MAXSP) = [real :: &
       &spread(1.0,1,(MAXSP))]


  !   COMMON STATEMENT FOR ESCOMN VARIABLE

  real, parameter :: BLKDAT_XMIN_BC(MAXSP_BC) = [real :: &
       &1.0, 1.0, 1.0, 0.5, 0.5, 0.5, 1.0, 0.5, 0.5, 1.0,&
       &1.0, 1.0, 1.0, 1.0, 1.0]

  real, parameter :: BLKDAT_DBHMID_BC(NDBHCL) = [real :: &
       &1.0,3.0,5.0,7.0,9.0,12.0,16.0,20.0,24.0,28.0]

  integer, parameter :: BLKDAT_ISPSPE_BC(NSPSPE_BC) = [integer :: &
       &11, 12, 13, 15]

  real, parameter :: BLKDAT_BNORML_BC(20) = [real :: &
       &spread(1.0,1,3),1.046,1.093,1.139,1.186,1.232,&
       &1.278,1.325,1.371,1.418,1.464,1.510,1.557,1.603,1.649,1.696,&
       &1.742,1.789]

  real, parameter :: BLKDAT_HHTMAX_BC(MAXSP_BC) = [real :: &
       &23.0,27.0,spread(21.0,1,2),22.0,20.0,24.0,spread(18.0,1,2),17.0,spread(20.0,1,3),&
       &21.0,20.0]

  integer, parameter :: BLKDAT_IFORCD_BC(MXFRCDS_BC) = [integer :: &
       &spread(0,1,(MXFRCDS_BC))]

  integer, parameter :: BLKDAT_IFORST_BC(MXFRCDS_BC) = [integer :: &
       &spread(0,1,(MXFRCDS_BC))]


  !     &  IFORCD /103,104,105,106,621,110,113,114,116,117,
  !     &         118,109,111,112,412,402,  0,  0,  0,  0/,
  !     &  IFORST / 3,  4,  5,  4,  7, 10,  4, 14, 16, 17,
  !     &           4,  9, 11, 12, 19, 20,  4,  4,  4,  4/

  !     OCURHT ZEROES OUT PROBABILITIES WHICH CANNOT OCCUR BY DEFINITION.
  !     OCURNF ZEROES OUT PROBABILITIES ON NATIONAL FORESTS BY SPECIES.
  !     - SET to 0; NOT USED IN STRP VERSION

  real, parameter :: BLKDAT_OCURHT_BC(16,MAXSP_BC) = reshape([real :: &
       &spread(0.0,1,(16)*(MAXSP_BC))], [16,MAXSP_BC])

  real, parameter :: BLKDAT_OCURNF_BC(20,MAXSP_BC) = reshape([real :: &
       &spread(0.0,1,(20)*(MAXSP_BC))], [20,MAXSP_BC])


  !     JTYPE NOT USED IN BC VARIANT

  integer, parameter :: BLKDAT_JTYPE_BC(122) = [integer :: &
       &spread(0,1,(122))]

  character(len=4), parameter :: BLKDAT_NSP_BC(MAXSP_BC,3) = reshape([character(len=4) :: &
       &'PW1','LW1','FD1','BG1','HW1','CW1','PL1','SE1','BL1',&
       &'PY1','EP1','AT1','AC1','OC1','OH1','PW2','LW2','FD2','BG2',&
       &'HW2','CW2','PL2','SE2','BL2','PY2','EP2','AT2','AC2','OC2',&
       &'OH2','PW3','LW3','FD3','BG3','HW3','CW3','PL3','SE3','BL3',&
       &'PY3','EP3','AT3','AC3','OC3','OH3'], [MAXSP_BC,3])


  !     SPECIES LIST FOR BC VARIANT.

  !     1 = WESTERN WHITE PINE (WP)     [PW]
  !     2 = WESTERN LARCH (WL)          [LW]
  !     3 = DOUGLAS-FIR (DF)            [FD]
  !     4 = GRAND FIR (GF)              [BG]
  !     5 = WESTERN HEMLOCK (WH)        [HW]
  !     6 = WESTERN REDCEDAR (RC)       [CW]
  !     7 = LODGEPOLE PINE (LP)         [PL]
  !     8 = ENGELMANN SPRUCE (ES)       [SE] ! aka SX
  !     9 = SUBALPINE FIR (AF)          [BL]
  !    10 = PONDEROSA PINE (PP)         [PY]
  !    11 = BIRCH (PB)                  [EP] 24 in WC
  !    12 = ASPEN (AS)                  [AT] 26 in WC
  !    13 = COTTONWOOD (CW)             [AC] 27 in WC
  !    14 = OTHER CONIFER (OC)          [  ] ! FD
  !    15 = OTHER HARDWOOD (OH)         [  ] ! EP

  !   COMMON STATEMENT FOR COEFFS VARIABLES

  !     HT FOR EP,AT,AC TAKEN FROM WC-VARIANT

  real, parameter :: BLKDAT_HT1_BC(MAXSP_BC) = [real :: &
       &5.19988, 4.97407, 4.81519, 5.00233, 4.97331, 4.89564,&
       &4.62171, 4.92190, 4.76537, 4.92880, 5.152,   5.152,&
       &5.152,   4.81519, 5.152]

  real, parameter :: BLKDAT_HT2_BC(MAXSP_BC) = [real :: &
       &-9.26718,-6.78347,-7.29306,-8.19365,-8.19730,-8.39057,&
       &-5.32481,-8.30289,-7.61062,-9.32795,-13.576, -13.576,&
       &-13.576, -7.29306,-13.576]


  !     BEC-SPECIFIC RESIDUAL ERROR ESTIMATES ARE PROVIDED
  !     IN **DGF**

  ! divide by two here, rather than in DGF; otherwise sequential
  ! runs break down
  !      DATA SIGMAR/
  !    &   0.3814,  0.4243,  0.4243,  0.4166,  0.4011,  0.4125,
  !    &   0.3606,  0.4121,  0.4345,  0.4243,  0.5357,  0.5357,
  !    &   0.5357,  0.4243,  0.5357 /
  real, parameter :: BLKDAT_SIGMAR_BC(MAXSP_BC) = [real :: &
       &0.1907,  0.2122,  0.2122,  0.2083,  0.2006,  0.2063,&
       &0.1803,  0.2061,  0.2173,  0.2122,  0.2679,  0.2679,&
       &0.2679,  0.2122,  0.2679]

  ! ON: native initialization tables.

  !  SPECIES SPECIFIC BARK RATIOS.  FROM RAILE, G.K. 1982. ESTIMATING
  !  STUMP VOLUME. RES. PAP. NC-224, 4 P.

  real, parameter :: BLKDAT_BKRAT_ON(MAXSP_ON) = [real :: &
       &spread(.91,1,5),spread(.95,1,2),spread(.94,1,3),.95,spread(.91,1,3),spread(.94,1,2),.93,&
       &spread(.94,1,3),spread(.93,1,3),&
       &.94,.92,spread(.94,1,3),.92,spread(.91,1,4),spread(.92,1,3),spread(.94,1,3),spread(.92,1,3),spread(.94,1,6),&
       &spread(.92,1,20),spread(.91,1,2),.95,.94]

  real, parameter :: BLKDAT_COR2_ON(MAXSP) = [real :: &
       &spread(1.,1,(MAXSP))]

  real, parameter :: BLKDAT_HCOR2_ON(MAXSP) = [real :: &
       &spread(1.,1,(MAXSP))]

  real, parameter :: BLKDAT_RCOR2_ON(MAXSP) = [real :: &
       &spread(1.0,1,(MAXSP))]


  !   COMMON STATEMENT FOR ESCOMN VARIABLE
  !   HHTMAX, IFORST, OCURHT, AND OCURNF HAVE ALL BEEN SET TO ONE
  !   VALUE FOR THE LS & ON VARIANTS

  real, parameter :: BLKDAT_XMIN_ON(MAXSP_ON) = [real :: &
       &0.33, 0.33, 0.25, 0.25, 0.33, 0.25, 0.25, 0.33, 0.25, 0.50,&
       &0.33, 0.25, 0.25, 0.33, 0.33, 0.42, 0.42, 0.42, 1.00, 0.42,&
       &0.33, 0.33, 0.50, 0.42, 0.33, 0.25, 0.25, 0.25, 0.42, 0.33,&
       &0.33, 0.25, 0.33, 0.42, 0.33, 1.40, 0.50, 0.33, 0.33, 0.42,&
       &0.42, 0.42, 0.42, 0.50, 0.33, 0.33, 0.42, 0.58, 0.33, 0.33,&
       &0.25, 2.10, 0.42, 0.50, 0.25, 0.25, 0.25, 0.42, 0.33, 0.58,&
       &0.33, 2.10, 0.33, 4.70, 1.00, 2.10, 0.50, 2.10, 0.33, 0.33,&
       &0.25, 0.25]

  real, parameter :: BLKDAT_HHTMAX_ON(MAXSP_ON) = [real :: &
       &14., 20., 18., 18., 20., 18., 18., 20., 16., 24.,&
       &16., 16., 16., 16., 18., 24., 24., 18., 20., 26.,&
       &16., 12., 20., 22., 16., 16., 16., 14., 24., 16.,&
       &16., 14., 12., 20., 16., 20., 20., 14., 14., 20.,&
       &20., 24., 18., 20., 18., 20., 20., 24., 10., 16.,&
       &18., 20., 20., 20., 12., 18., 16., 20., 16., 24.,&
       &30., 20., 20., 20., 32., 20., 18., 20., 14., 20.,&
       &18., 16.]

  real, parameter :: BLKDAT_DBHMID_ON(NDBHCL) = [real :: &
       &1.0,3.0,5.0,7.0,9.0,12.0,16.0,20.0,24.0,28.0]

  real, parameter :: BLKDAT_BNORML_ON(20) = [real :: &
       &spread(1.0,1,3),1.046,1.093,1.139,1.186,1.232,&
       &1.278,1.325,1.371,1.418,1.464,1.510,1.557,1.603,1.649,1.696,&
       &1.742,1.789]

  integer, parameter :: BLKDAT_IFORST_ON(MXFRCDS_ON) = [integer :: &
       &spread(1,1,(MXFRCDS_ON))]

  integer, parameter :: BLKDAT_IFORCD_ON(MXFRCDS_ON) = [integer :: &
       &902,903,904,906,907,909,910,913,915,916,spread(0,1,10)]

  integer, parameter :: BLKDAT_ISPSPE_ON(NSPSPE_ON) = [integer :: &
       &15,16,17,18,19,20,21,22,23,24,25,26,27,28,29,30,31,32,&
       &33,34,35,36,37,38,39,40,41,42,43,45,46,47,48,50,51,&
       &52,53,54,55,56,57,58,59,60,61,62,63,64,65,66,67,68]


  !     OCURHT ZEROES OUT PROBABILITIES WHICH CANNOT OCCUR BY DEFINITION.

  real, parameter :: BLKDAT_OCURHT_ON(16,72) = reshape([real :: &
       &spread(1.0,1,(16)*(72))], [16,72])


  !     OCURNF ZEROES OUT PROBABILITIES ON NATIONAL FORESTS BY SPECIES.

  real, parameter :: BLKDAT_OCURNF_ON(20,72) = reshape([real :: &
       &spread(1.0,1,(20)*(72))], [20,72])

  integer, parameter :: BLKDAT_JTYPE_ON(122) = [integer :: &
       &spread(0,1,(122))]


  !     DATA NSP /'JP1','SC1','RN1','RP1','WP1','WS1','NS1','BF1','BS1',
  !    &  'TA1','WC1','EH1','OS1','RC1','BA1','GA1','CW1','SV1',
  !    &  'RM1','BC1','AE1','RL1','RE1','YB1','BW1','SM1','BM1','AB1',
  !    &  'WA1','WO1','SW1','BR1','CK1','RO1','BO1','NP1','BH1','PH1',
  !    &  'SH1','BT1','QA1','BP1','PB1','CH1','BN1','WN1','HH1','BK1',
  !    &  'NC1','BE1','ST1','MM1','AH1','AC1','HB1','DW1','HT1','AP1',
  !    &  'BG1','SY1','PR1','CC1','PL1','WI1','BL1','DM1','SS1','MA1',
  !    &  'JP2','SC2','RN2','RP2','WP2','WS2','NS2','BF2','BS2',
  !    &  'TA2','WC2','EH2','OS2','RC2','BA2','GA2','CW2','SV2',
  !    &  'RM2','BC2','AE2','RL2','RE2','YB2','BW2','SM2','BM2','AB2',
  !    &  'WA2','WO2','SW2','BR2','CK2','RO2','BO2','NP2','BH2','PH2',
  !    &  'SH2','BT2','QA2','BP2','PB2','CH2','BN2','WN2','HH2','BK2',
  !    &  'NC2','BE2','ST2','MM2','AH2','AC2','HB2','DW2','HT2','AP2',
  !    &  'BG2','SY2','PR2','CC2','PL2','WI2','BL2','DM2','SS2','MA2',
  !    &  'JP3','SC3','RN3','RP3','WP3','WS3','NS3','BF3','BS3',
  !    &  'TA3','WC3','EH3','OS3','RC3','BA3','GA3','CW3','SV3',
  !    &  'RM3','BC3','AE3','RL3','RE3','YB3','BW3','SM3','BM3','AB3',
  !    &  'WA3','WO3','SW3','BR3','CK3','RO3','BO3','NP3','BH3','PH3',
  !    &  'SH3','BT3','QA3','BP3','PB3','CH3','BN3','WN3','HH3','BK3',
  !    &  'NC3','BE3','ST3','MM3','AH3','AC3','HB3','DW3','HT3','AP3',
  !    &  'BG3','SY3','PR3','CC3','PL3','WI3','BL3','DM3','SS3','MA3'/

  character(len=4), parameter :: BLKDAT_NSP_ON(MAXSP_ON,3) = reshape([character(len=4) :: &
       &'PJ1','PS1','RN1','RP1','PW1','SW1','SN1','BF1','SB1',&
       &'TA1','CE1','HE1','SO1','CR1','AB1','AR1','CW1','MV1',&
       &'MR1','CB1','EW1','ES1','ER1','BY1','BD1','MH1','MB1','BE1',&
       &'AW1','OW1','OP1','OB1','OC1','OR1','BO1','PN1','HB1','HP1',&
       &'HU1','PG1','PT1','PB1','BW1','CH1','BT1','WB1','IW1','LB1',&
       &'NC1','MM1','MS1','MT1','BB1','CA1','BH1','DF1','HT1','ML1',&
       &'GB1','SY1','CP1','CC1','PL1','WI1','WI1','WI1','SS1','AM1',&
       &'JP1','WP1','SP1','BP1',&
       &'PJ2','PS2','RN2','RP2','PW2','SW2','SN2','BF2','SB2',&
       &'TA2','CE2','HE2','SO2','CR2','AB2','AR2','CW2','MV2',&
       &'MR2','CB2','EW2','ES2','ER2','BY2','BD2','MH2','MB2','BE2',&
       &'AW2','OW2','OP2','OB2','OC2','OR2','BO2','PN2','HB2','HP2',&
       &'HU2','PG2','PT2','PB2','BW2','CH2','BT2','WB2','IW2','LB2',&
       &'NC2','MM2','MS2','MT2','BB2','CA2','BH2','DF2','HT2','ML2',&
       &'GB2','SY2','CP2','CC2','PL2','WI2','WI2','WI2','SS2','AM2',&
       &'JP2','WP2','SP2','BP2',&
       &'PJ3','PS3','RN3','RP3','PW3','SW3','SN3','BF3','SB3',&
       &'TA3','CE3','HE3','SO3','CR3','AB3','AR3','CW3','MV3',&
       &'MR3','CB3','EW3','ES3','ER3','BY3','BD3','MH3','MB3','BE3',&
       &'AW3','OW3','OP3','OB3','OC3','OR3','BO3','PN3','HB3','HP3',&
       &'HU3','PG3','PT3','PB3','BW3','CH3','BT3','WB3','IW3','LB3',&
       &'NC3','MM3','MS3','MT3','BB3','CA3','BH3','DF3','HT3','ML3',&
       &'GB3','SY3','CP3','CC3','PL3','WI3','WI3','WI3','SS3','AM3',&
       &'JP3','WP3','SP3','BP3'], [MAXSP_ON,3])


  !     SPECIES LIST FOR ONTARIO -

  !     1 = JACK PINE NATURAL (PJ)
  !     2 = SCOTCH PINE (PS)
  !     3 = RED PINE NATURAL (RN)
  !     4 = PLANTED RED PINE (RP) (was red pine (plantation))
  !     5 = EASTERN WHITE PINE NATURAL (PW)
  !     6 = WHITE SPRUCE NATURAL (SW)
  !     7 = NORWAY SPRUCE (SN)
  !     8 = BALSAM FIR (BF)
  !     9 = BLACK SPRUCE NATURAL (SB)
  !    10 = TAMARACK (TA)
  !    11 = NORTHERN WHITE-CEDAR (CE)
  !    12 = EASTERN HEMLOCK (HE)
  !    13 = OTHER SOFTWOOD SPECIES (SO)
  !    14 = EASTERN REDCEDAR (CR)
  !    15 = BLACK ASH (AB)
  !    16 = GREEN ASH (AR)
  !    17 = EASTERN COTTONWOOD (CW)
  !    18 = SILVER MAPLE (MV)
  !    19 = RED MAPLE (MR)
  !    20 = BLACK CHERRY (CB)
  !    21 = AMERICAN ELM (EW)
  !    22 = SLIPPERY ELM (ES)
  !    23 = ROCK ELM (ER)
  !    24 = YELLOW BIRCH (BY)
  !    25 = AMERICAN BASSWOOD (BD)
  !    26 = SUGAR MAPLE (MH)
  !    27 = BLACK MAPLE (MB)
  !    28 = AMERICAN BEECH (BE)
  !    29 = WHITE ASH (AW)
  !    30 = WHITE OAK (OW)
  !    31 = SWAMP WHITE OAK (OP)
  !    32 = BUR OAK (OB)
  !    33 = CHINKAPIN OAK (OC)
  !    34 = NORTHERN RED OAK (OR)
  !    35 = BLACK OAK (BO)
  !    36 = NORTHERN PIN OAK (PN)
  !    37 = BITTERNUT HICKORY (HB)
  !    38 = PIGNUT HICKORY (HP)
  !    39 = SHAGBARK HICKORY (HU)
  !    40 = LARGETOOTH ASPEN (PG) (was bigtooth aspen)
  !    41 = TREMBLING ASPEN (PT) (was quaking aspen)
  !    42 = BALSAM POPLAR (PB)
  !    43 = PAPER BIRCH (BW)
  !    44 = COMMERCIAL HARDWOOD SPECIES (CH)
  !    45 = BUTTERNUT (BT)
  !    46 = BLACK WALNUT (WB)
  !    47 = IRONWOOD (IW) (was eastern hophornbeam)
  !    48 = BLACK LOCUST (LB)
  !    49 = NON-COMMERCIAL HARDWOOD SPECIES (NC)
  !    50 = BOXELDER (MM)
  !    51 = STRIPED MAPLE (MS)
  !    52 = MOUNTAIN MAPLE (MT)
  !    53 = AMERICAN HORNBEAM (BB)
  !    54 = AMERICAN CHESTNUT (CA)
  !    55 = HACKBERRY (BH)
  !    56 = FLOWERING DOGWOOD (DF)
  !    57 = HAWTHORN SPECIES (HT)
  !    58 = APPLE SPECIES (ML)
  !    59 = BLACKGUM (GB)
  !    60 = SYCAMORE (SY)
  !    61 = PIN CHERRY (CP)
  !    62 = CHOKECHERRY (CC)
  !    63 = PLUMS, CHERRIES (PL)
  !    64 = WILLOW SPECIES (WI)
  !    65 = BLACK WILLOW (WI)
  !    66 = DIAMOND WILLOW (WI)
  !    67 = SASSAFRAS (SS)
  !    68 = AMERICAN MOUNTAIN ASH (AM)
  !    69 = PLANTED JACK PINE (JP) (was jack pine (plantation))
  !    70 = PLANTED WHITE PINE (WP) (was white pine (plantation))
  !    71 = PLANTED WHITE SPRUCE (SP) (was white spruce (plantation))
  !    72 = PLANTED BLACK SPRUCE (BP) (was black spruce (plantation))

  !  SIGMAR ARE THE ERROR TERMS FOR DIAMETER GROWTH.  THESE COEFFICIENTS
  !  ARE THE ROOT MEAN SQUARE ERROR FOR EACH SPECIES.

  real, parameter :: BLKDAT_SIGMAR_ON(MAXSP_ON) = [real :: &
       &spread(.205,1,2),spread(.270,1,2),.161,spread(.197,1,2),.149,.080,.108,.128,.118,&
       &spread(.205,1,2),spread(.145,1,2),spread(.178,1,4),spread(.234,1,3),.128,.201,spread(.240,1,3),.186,&
       &spread(.105,1,4),.130,spread(.114,1,2),spread(.140,1,3),.153,spread(.211,1,2),.156,spread(.23,1,25),&
       &.205,.161,.197,.080]


  !     DATA STATEMENTS FOR VARIABLES IN VARCOM COMMON BLOCK IN THE
  !     FOLLOWING DATA STATEMENTS, DF IS USED FOR OT, AND WF FOR RC

  real, parameter :: BLKDAT_HT1_ON(MAXSP_ON) = [real :: &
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
       &4.3383,   4.4207,   4.5084,   4.6090,   4.5084,   4.5084]

  real, parameter :: BLKDAT_HT2_ON(MAXSP_ON) = [real :: &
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
       &-4.5018,  -5.1435,  -6.0116,  -6.1896,  -6.0116,  -6.0116]

  ! CI: native initialization tables.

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

  real, parameter :: BLKDAT_BKRAT_CI(MAXSP_CI) = [real :: &
       &0.0,   0.0,   0.0,   0.0,   0.0,&
       &0.0,   0.0,   0.0,   0.0,   0.0,&
       &0.0,   0.0,   0.0,   0.0,   0.0,&
       &0.0,   0.0,   0.0,   0.0]

  real, parameter :: BLKDAT_COR2_CI(MAXSP) = [real :: &
       &spread(1.,1,(MAXSP))]

  real, parameter :: BLKDAT_HCOR2_CI(MAXSP) = [real :: &
       &spread(1.,1,(MAXSP))]

  real, parameter :: BLKDAT_RCOR2_CI(MAXSP) = [real :: &
       &spread(1.,1,(MAXSP))]


  !   COMMON STATEMENT FOR ESCOMN VARIABLE

  real, parameter :: BLKDAT_XMIN_CI(MAXSP_CI) = [real :: &
       &1.0, 1.0, 1.0, 0.5, 0.5, 0.5, 1.0, 0.5, 0.5, 1.0,&
       &1.0, 1.0, 6.0, 0.5, 0.5, 1.0, 3.0, 0.5, 3.0]

  real, parameter :: BLKDAT_DBHMID_CI(NDBHCL) = [real :: &
       &1.0,3.0,5.0,7.0,9.0,12.0,16.0,20.0,24.0,28.0]

  integer, parameter :: BLKDAT_ISPSPE_CI(NSPSPE_CI) = [integer :: &
       &12,13,17]

  real, parameter :: BLKDAT_BNORML_CI(20) = [real :: &
       &spread(1.0,1,3),1.046,1.093,1.139,1.186,1.232,1.278,1.325,&
       &1.371,1.418,1.464,1.510,1.557,1.603,1.649,1.696,1.742,1.789]

  real, parameter :: BLKDAT_HHTMAX_CI(MAXSP_CI) = [real :: &
       &23.0, 27.0, 21.0, 21.0, 22.0, 20.0, 24.0, 18.0, 18.0, 17.0,&
       &27.0, 27.0, 16.0,  6.0,  6.0, 27.0, 16.0, 22.0, 16.0]

  integer, parameter :: BLKDAT_IFORCD_CI(MXFRCDS_CI) = [integer :: &
       &103,104,105,106,621,110,113,114,116,117,&
       &118,109,111,112,412,402,108,102,115,  0]

  integer, parameter :: BLKDAT_IFORST_CI(MXFRCDS_CI) = [integer :: &
       &3,  4,  5,  4,  7, 10,  4, 14, 16, 17,&
       &4,  9, 11, 12, 19, 20, 11,  9, 12,  4]


  !     OCURHT ZEROES OUT PROBABILITIES WHICH CANNOT OCCUR BY DEFINITION.
  !     DIMENSIONED AT (16,MAXSP) WHERE THE FIRST INDEX IS A HABITAT TYPE.

  real, parameter :: BLKDAT_OCURHT_CI(16,MAXSP_CI) = reshape([real :: &
       &0., 0., 0., 0., 1., 1., 1., 1., 1., 1., 0., 1., 1., 0., 1., 0.,&
       &1., 1., 1., 1., 1., 1., 1., 1., 1., 1., 1., 1., 1., 0., 1., 0.,&
       &1., 1., 1., 1., 1., 1., 1., 1., 1., 1., 1., 1., 1., 1., 1., 0.,&
       &0., 0., 0., 0., 1., 1., 1., 1., 1., 1., 1., 1., 1., 1., 1., 0.,&
       &0., 0., 0., 0., 0., 0., 0., 0., 0., 1., 0., 0., 0., 0., 0., 0.,&
       &0., 0., 0., 0., 0., 0., 0., 0., 1., 1., 0., 0., 0., 0., 0., 0.,&
       &1., 1., 1., 1., 1., 1., 1., 1., 1., 1., 1., 1., 1., 1., 1., 1.,&
       &0., 0., 0., 0., 1., 1., 1., 1., 1., 1., 1., 1., 1., 1., 1., 1.,&
       &0., 0., 0., 0., 1., 1., 1., 0., 1., 1., 1., 1., 1., 1., 1., 1.,&
       &1., 1., 1., 1., 1., 1., 1., 1., 1., 0., 0., 0., 0., 0., 0., 0.,&
       &0., 0., 0., 0., 0., 0., 0., 0., 0., 0., 0., 0., 0., 0., 0., 0.,&
       &0., 0., 0., 0., 0., 0., 0., 0., 0., 0., 0., 0., 0., 0., 0., 0.,&
       &0., 0., 0., 0., 0., 0., 0., 0., 0., 0., 0., 0., 0., 0., 0., 0.,&
       &0., 0., 0., 0., 0., 0., 0., 0., 0., 0., 0., 0., 0., 0., 0., 0.,&
       &0., 0., 0., 0., 0., 0., 0., 0., 0., 0., 0., 0., 0., 0., 0., 0.,&
       &0., 0., 0., 0., 0., 0., 0., 0., 0., 0., 0., 0., 0., 0., 0., 0.,&
       &0., 0., 0., 0., 0., 0., 0., 0., 0., 0., 0., 0., 0., 0., 0., 0.,&
       &0., 0., 0., 0., 0., 0., 0., 0., 0., 0., 0., 0., 0., 0., 0., 0.,&
       &0., 0., 0., 0., 0., 0., 0., 0., 0., 0., 0., 0., 0., 0., 0., 0.], [16,MAXSP_CI])


  !     OCURNF ZEROES OUT PROBABILITIES ON NATIONAL FORESTS BY SPECIES.
  !     DIMENSIONED AT (20,MAXSP) WHERE THE FIRST INDEX IS A NATIONAL FOREST.

  real, parameter :: BLKDAT_OCURNF_CI(20,MAXSP_CI) = reshape([real :: &
       &0., 0., 0., 1., 1., 0., 1., 0., 0., 1., 0., 0., 0., 1., 0.,&
       &1., 0., 0., 0., 0.,&
       &0., 0., 1., 1., 1., 0., 1., 0., 1., 1., 0., 0., 0., 1., 0.,&
       &1., 1., 0., 1., 1.,&
       &0., 0., 1., 1., 1., 0., 1., 0., 1., 1., 1., 1., 0., 1., 0.,&
       &1., 1., 0., 1., 1.,&
       &0., 0., 1., 1., 1., 0., 1., 0., 0., 1., 0., 0., 0., 1., 0.,&
       &1., 1., 0., 1., 1.,&
       &0., 0., 0., 1., 1., 0., 1., 0., 0., 0., 0., 0., 0., 1., 0.,&
       &1., 0., 0., 0., 0.,&
       &0., 0., 0., 1., 1., 0., 1., 0., 0., 0., 0., 0., 0., 1., 0.,&
       &1., 1., 0., 0., 0.,&
       &0., 0., 1., 1., 1., 0., 1., 0., 1., 1., 1., 1., 0., 1., 0.,&
       &1., 1., 0., 1., 1.,&
       &0., 0., 1., 1., 1., 0., 1., 0., 1., 1., 1., 1., 0., 1., 0.,&
       &1., 1., 0., 1., 1.,&
       &0., 0., 1., 1., 1., 0., 1., 0., 1., 1., 1., 1., 0., 1., 0.,&
       &1., 1., 0., 1., 1.,&
       &0., 0., 1., 1., 1., 0., 1., 0., 1., 0., 0., 0., 0., 1., 0.,&
       &1., 1., 0., 1., 1.,&
       &0., 0., 0., 0., 0., 0., 0., 0., 0., 0., 0., 0., 0., 0., 0.,&
       &0., 0., 0., 0., 0.,&
       &0., 0., 0., 0., 0., 0., 0., 0., 0., 0., 0., 0., 0., 0., 0.,&
       &0., 0., 0., 0., 0.,&
       &0., 0., 0., 0., 0., 0., 0., 0., 0., 0., 0., 0., 0., 0., 0.,&
       &0., 0., 0., 0., 0.,&
       &0., 0., 0., 0., 0., 0., 0., 0., 0., 0., 0., 0., 0., 0., 0.,&
       &0., 0., 0., 0., 0.,&
       &0., 0., 0., 0., 0., 0., 0., 0., 0., 0., 0., 0., 0., 0., 0.,&
       &0., 0., 0., 0., 0.,&
       &0., 0., 0., 0., 0., 0., 0., 0., 0., 0., 0., 0., 0., 0., 0.,&
       &0., 0., 0., 0., 0.,&
       &0., 0., 0., 0., 0., 0., 0., 0., 0., 0., 0., 0., 0., 0., 0.,&
       &0., 0., 0., 0., 0.,&
       &0., 0., 0., 0., 0., 0., 0., 0., 0., 0., 0., 0., 0., 0., 0.,&
       &0., 0., 0., 0., 0.,&
       &0., 0., 0., 0., 0., 0., 0., 0., 0., 0., 0., 0., 0., 0., 0.,&
       &0., 0., 0., 0., 0.], [20,MAXSP_CI])

  integer, parameter :: BLKDAT_JTYPE_CI(122) = [integer :: &
       &130,170,250,260,280,290,310,320,330,420,&
       &470,510,520,530,540,550,570,610,620,640,&
       &660,670,680,690,710,720,730,830,850,999,spread(0,1,92)]

  character(len=4), parameter :: BLKDAT_NSP_CI(MAXSP_CI,3) = reshape([character(len=4) :: &
       &'WP1','WL1','DF1','GF1','WH1','RC1','LP1','ES1','AF1','PP1',&
       &'WB1','PY1','AS1','WJ1','MC1','LM1','CW1','OS1','OH1',&
       &'WP2','WL2','DF2','GF2','WH2','RC2','LP2','ES2','AF2','PP2',&
       &'WB2','PY2','AS2','WJ2','MC2','LM2','CW2','OS2','OH2',&
       &'WP3','WL3','DF3','GF3','WH3','RC3','LP3','ES3','AF3','PP3',&
       &'WB3','PY3','AS3','WJ3','MC3','LM3','CW3','OS3','OH3'], [MAXSP_CI,3])


  !      COMMON STATEMENT FOR CICOM VARIABLES.

  integer, parameter :: BLKDAT_ICITYP_CI(130) = [integer :: &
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

  real, parameter :: BLKDAT_HT1_CI(MAXSP_CI) = [real :: &
       &5.19988,   5.16306,   4.94866,   5.02706,   5.02706,&
       &5.16306,   4.80016,   5.09964,   4.91417,     4.993,&
       &4.19200,   4.19200,   4.44210,    3.2000,    5.1520,&
       &4.19200,   4.44210,   4.80016,   4.44210]

  real, parameter :: BLKDAT_HT2_CI(MAXSP_CI) = [real :: &
       &-9.26718,  -9.25656,  -9.75378, -11.21681, -11.21681,&
       &-9.25656,  -6.51738, -10.79269,  -9.36400,   -12.430,&
       &-5.16510,  -5.16510,  -6.54050,   -5.0000,  -13.5760,&
       &-5.16510,  -6.54050,  -6.51738,  -6.54050]

  real, parameter :: BLKDAT_SIGMAR_CI(MAXSP_CI) = [real :: &
       &0.230,     0.206,     0.267,     0.260,     0.260,&
       &0.206,     0.203,     0.232,     0.245,     0.230,&
       &0.4671,    0.4671,    0.3750,       0.2,    0.5357,&
       &0.4671,    0.2000,     0.203,    0.2000]

  ! CS: native initialization tables.
  real, parameter :: BLKDAT_BKRAT_CS(MAXSP_CS) = [real :: &
       &spread(.95,1,2),spread(.93,1,3),spread(.91,1,4),spread(.95,1,4),spread(.93,1,11),&
       &spread(.95,1,3),.91,spread(.95,1,4),spread(.93,1,8),&
       &.95,spread(.93,1,6),spread(.91,1,3),spread(.93,1,34),spread(.95,1,12)]

  real, parameter :: BLKDAT_COR2_CS(MAXSP) = [real :: &
       &spread(1.,1,(MAXSP))]

  real, parameter :: BLKDAT_HCOR2_CS(MAXSP) = [real :: &
       &spread(1.,1,(MAXSP))]

  real, parameter :: BLKDAT_RCOR2_CS(MAXSP) = [real :: &
       &spread(1.0,1,(MAXSP))]


  !   COMMON STATEMENT FOR ESCOMN VARIABLE

  !   HHTMAX, IFORST, OCURHT, AND OCURNF HAVE ALL BEEN SET TO ONE
  !   VALUE FOR THE LS VARIANT.

  real, parameter :: BLKDAT_XMIN_CS(MAXSP_CS) = [real :: &
       &0.33, 2.10, 0.25, 0.42, 0.25, 0.25, 0.33, 0.33, 0.33, 0.33,&
       &3.59, 0.33, 0.33, 0.33, 0.33, 0.33, 0.33, 0.33, 0.33, 0.33,&
       &0.33, 0.33, 0.33, 0.25, 0.33, 0.42, 0.50, 0.42, 1.00, 0.33,&
       &0.42, 0.42, 0.33, 0.33, 0.25, 0.50, 0.33, 0.50, 0.33, 0.50,&
       &0.42, 0.33, 0.25, 0.42, 0.42, 0.42, 0.33, 0.42, 0.33, 0.33,&
       &0.33, 2.80, 0.33, 0.33, 0.25, 0.33, 0.25, 2.80, 0.33, 1.40,&
       &0.33, 0.25, 0.50, 0.33, 1.40, 0.25, 0.50, 1.40, 0.50, 0.55,&
       &0.63, 0.25, 5.00, 0.42, 0.42, 0.42, 0.58, 1.40, 0.58, 1.40,&
       &0.33, 0.33, 4.70, 1.00, 0.33, 0.42, 2.10, 0.25, 0.25, 0.50,&
       &0.25, 0.33, 0.42, 2.10, 0.42, 0.33]

  real, parameter :: BLKDAT_HHTMAX_CS(MAXSP_CS) = [real :: &
       &16., 27., 14., 14., 14., 16., 20., 20., 18., 16.,&
       &20., 20., 16., 14., 14., 14., 18., 14., 14., 14.,&
       &14., 14., 14., 14., 18., 28., 20., 24., 20., 16.,&
       &18., 26., 16., 14., 12., 20., 16., 20., 12., 20.,&
       &24., 16., 16., 24., 24., 24., 16., 20., 16., 16.,&
       &16., 20., 12., 16., 14., 12., 12., 20., 16., 20.,&
       &14., 14., 20., 16., 20., 14., 20., 20., 18., 20.,&
       &20., 12., 20., 24., 20., 20., 24., 20., 24., 20.,&
       &18., 18., 20., 32., 10., 20., 20., 18., 16., 20.,&
       &12., 20., 20., 20., 20., 16.]

  real, parameter :: BLKDAT_DBHMID_CS(NDBHCL) = [real :: &
       &1.0,3.0,5.0,7.0,9.0,12.0,16.0,20.0,24.0,28.0]

  real, parameter :: BLKDAT_BNORML_CS(20) = [real :: &
       &spread(1.0,1,3),1.046,1.093,1.139,1.186,1.232,&
       &1.278,1.325,1.371,1.418,1.464,1.510,1.557,1.603,1.649,1.696,&
       &1.742,1.789]

  integer, parameter :: BLKDAT_IFORST_CS(MXFRCDS_CS) = [integer :: &
       &spread(1,1,(MXFRCDS_CS))]

  integer, parameter :: BLKDAT_IFORCD_CS(MXFRCDS_CS) = [integer :: &
       &905,908,911,spread(0,1,17)]

  integer, parameter :: BLKDAT_ISPSPE_CS(NSPSPE_CS) = [integer :: &
       &3,8,9,10,11,12,13,14,15,16,17,18,19,20,21,22,23,24,25,26,&
       &27,28,29,30,31,32,33,34,35,36,37,38,39,40,41,42,43,44,45,&
       &46,47,48,49,50,51,52,53,54,55,56,57,58,59,60,61,62,63,64,&
       &65,66,67,69,70,71,72,73,74,75,76,77,79,80,81,82,83,84,86,&
       &87,88,89,90,91,92,93,94,95,96]


  !     OCURHT ZEROES OUT PROBABILITIES WHICH CANNOT OCCUR BY DEFINITION.

  real, parameter :: BLKDAT_OCURHT_CS(16,MAXSP_CS) = reshape([real :: &
       &spread(1.0,1,(16)*(MAXSP_CS))], [16,MAXSP_CS])


  !     OCURNF ZEROES OUT PROBABILITIES ON NATIONAL FORESTS BY SPECIES.

  real, parameter :: BLKDAT_OCURNF_CS(20,MAXSP_CS) = reshape([real :: &
       &spread(1.0,1,(20)*(MAXSP_CS))], [20,MAXSP_CS])

  integer, parameter :: BLKDAT_JTYPE_CS(122) = [integer :: &
       &spread(0,1,(122))]

  character(len=4), parameter :: BLKDAT_NSP_CS(MAXSP_CS,3) = reshape([character(len=4) :: &
       &'RC1','JU1','SP1','VP1','LP1','OS1','WP1','WN1','BN1',&
       &'TL1','TS1','WT1','BG1','__1','SH1','SL1','MH1','PH1','HI1',&
       &'WH1','BH1','PE1','BI1','AB1','BA1','PA1','UA1','EC1','RM1','BE1'&
       &,'SV1','BC1','AE1','SG1','HK1','WE1','EL1','SI1','RL1','RE1',&
       &'YP1','BW1','SM1','AS1','WA1','GA1','WO1','RO1','SK1','BO1',&
       &'SO1','BJ1','CK1','SW1','BR1','SN1','PO1','DO1','CO1','PN1',&
       &'CB1','QI1','OV1','WK1','NK1','WL1','QS1','__1','SS1','OB1',&
       &'CA1','PS1','HL1','BP1','BT1','QA1','BK1','__1','SY1','BY1',&
       &'RB1','SU1','WI1','BL1','OH1','AH1','RD1','DW1','HT1','KC1',&
       &'OO1','CT1','MV1','MB1','HH1','SD1','RC2','JU2','SP2','VP2',&
       &'LP2','OS2','WP2','WN2','BN2','TL2','TS2','WT2','BG2','__2',&
       &'SH2','SL2','MH2','PH2','HI2','WH2','BH2','PE2','BI2','AB2',&
       &'BA2','PA2','UA2','EC2','RM2','BE2','SV2','BC2','AE2','SG2',&
       &'HK2','WE2','EL2','SI2','RL2','RE2','YP2','BW2','SM2','AS2',&
       &'WA2','GA2','WO2','RO2','SK2','BO2','SO2','BJ2','CK2','SW2',&
       &'BR2','SN2','PO2','DO2','CO2','PN2','CB2','QI2','OV2','WK2',&
       &'NK2','WL2','QS2','__2','SS2','OB2','CA2','PS2','HL2','BP2',&
       &'BT2','QA2','BK2','__2','SY2','BY2','RB2','SU2','WI2','BL2',&
       &'OH2','AH2','RD2','DW2','HT2','KC2','OO2','CT2','MV2','MB2',&
       &'HH2','SD2','RC3','JU3','SP3','VP3','LP3','OS3','WP3','WN3',&
       &'BN3','TL3','TS3','WT3','BG3','__3','SH3','SL3','MH3','PH3',&
       &'HI3','WH3','BH3','PE3','BI3','AB3','BA3','PA3','UA3','EC3',&
       &'RM3','BE3','SV3','BC3','AE3','SG3','HK3','WE3','EL3','SI3',&
       &'RL3','RE3','YP3','BW3','SM3','AS3','WA3','GA3','WO3','RO3',&
       &'SK3','BO3','SO3','BJ3','CK3','SW3','BR3','SN3','PO3','DO3',&
       &'CO3','PN3','CB3','QI3','OV3','WK3','NK3','WL3','QS3','__3',&
       &'SS3','OB3','CA3','PS3','HL3','BP3','BT3','QA3','BK3','__3',&
       &'SY3','BY3','RB3','SU3','WI3','BL3','OH3','AH3','RD3','DW3',&
       &'HT3','KC3','OO3','CT3','MV3','MB3','HH3','SD3'], [MAXSP_CS,3])


  !     SPECIES LIST FOR CENTRAL STATES

  !     1 = EASTERN REDCEDAR (RC)
  !     2 = JUNIPER (JU)
  !     3 = SHORTLEAF PINE (SP)
  !     4 = VIRGINIA PINE (VP)
  !     5 = LOBLOLLY PINE (LP)
  !     6 = OTHER SOFTWOOD (OS)
  !     7 = EASTERN WHITE PINE (WP)
  !     8 = BLACK WALNUT (WN)
  !     9 = BUTTERNUT (BN)
  !    10 = TUPELO (TL)
  !    11 = SWAMP TUPELO (TS)
  !    12 = WATER TUPELO (WT)
  !    13 = BLACKGUM (BG)
  !    14 = ---
  !    15 = SHAGBARK HICKORY (SH)
  !    16 = SHELLBARK HICKORY (SL)
  !    17 = MOCKERNUT HICKORY (MH)
  !    18 = PIGNUT HICKORY (PH)
  !    19 = HICKORY (HI)
  !    20 = WATER HICKORY (WH)
  !    21 = BITTERNUT HICKORY (BH)
  !    22 = PECAN (PE)
  !    23 = BLACK HICKORY (BI)
  !    24 = AMERICAN BEECH (AB)
  !    25 = BLACK ASH (BA)
  !    26 = PUMPKIN ASH (PA)
  !    27 = BLUE ASH (UA)
  !    28 = EASTERN COTTONWOOD (EC)
  !    29 = RED MAPLE (RM)
  !    30 = BOXELDER (BE)
  !    31 = SILVER MAPLE (SV)
  !    32 = BLACK CHERRY (BC)
  !    33 = AMERICAN ELM (AE)
  !    34 = SUGARBERRY (SG)
  !    35 = COMMON HACKBERRY (HK)
  !    36 = WINGED ELM (WE)
  !    37 = ELM (EL)
  !    38 = SIBERIAN ELM (SI)
  !    39 = SLIPPERY (RED) ELM (RL)
  !    40 = ROCK ELM (RE)
  !    41 = TULIPTREE (YP)
  !    42 = AMERICAN BASSWOOD (BW)
  !    43 = SUGAR MAPLE (SM)
  !    44 = ASH (AS)
  !    45 = WHITE ASH (WA)
  !    46 = GREEN ASH (GA)
  !    47 = WHITE OAK (WO)
  !    48 = NORTHERN RED OAK (RO)
  !    49 = SOUTHERN RED OAK (SK)
  !    50 = BLACK OAK (BO)
  !    51 = SCARLET OAK (SO)
  !    52 = BLACKJACK OAK (BJ)
  !    53 = CHINKAPIN OAK (CK)
  !    54 = SWAMP WHITE OAK (SW)
  !    55 = BUR OAK (BR)
  !    56 = SWAMP CHESTNUT OAK (SN)
  !    57 = POST OAK (PO)
  !    58 = BOTTOMLAND POST OAK (DO)
  !    59 = CHESTNUT OAK (CO)
  !    60 = PIN OAK (PN)
  !    61 = CHERRYBARK OAK (CB)
  !    62 = SHINGLE OAK (QI)
  !    63 = OVERCUP OAK (OV)
  !    64 = WATER OAK (WK)
  !    65 = NUTTALL OAK (NK)
  !    66 = WILLOW OAK (WL)
  !    67 = SHUMARD'S OAK (QS)
  !    68 = ---
  !    69 = SASSAFRAS (SS)
  !    70 = OHIO BUCKEYE (OB)
  !    71 = CATALPA (CA)
  !    72 = COMMON PERSIMMON (PS)
  !    73 = HONEYLOCUST (HL)
  !    74 = BALSAM POPLAR (BP)
  !    75 = BIGTOOTH ASPEN (BT)
  !    76 = QUAKING ASPEN (QA)
  !    77 = BLACK LOCUST (BK)
  !    78 = ---
  !    79 = SYCAMORE (SY)
  !    80 = BALD CYPRESS (BY)
  !    81 = RIVER BIRCH (RB)
  !    82 = SWEETGUM (SU)
  !    83 = WILLOW (WI)
  !    84 = BLACK WILLOW (BL)
  !    85 = OTHER HARDWOOD (OH)
  !    86 = AMERICAN HORNBEAM (AH)
  !    87 = EASTERN REDBUD (RD)
  !    88 = FLOWERING DOGWOOD (DW)
  !    89 = HAWTHORN (HT)
  !    90 = KENTUCKY COFFEETREE (KC)
  !    91 = OSAGE-ORANGE (OO)
  !    92 = CUCUMBER TREE (CT)
  !    93 = SWEETBAY (MV)
  !    94 = MULBERRY  (MB)
  !    95 = HOPHORNBEAM (HH)
  !    96 = SOURWOOD (SD)

  !  SIGMAR ARE THE ERROR TERMS FOR DIAMETER GROWTH.  THESE COEFFICIENTS
  !  ARE THE ROOT MEAN SQUARE ERROR FOR EACH EQUATION.

  real, parameter :: BLKDAT_SIGMAR_CS(MAXSP_CS) = [real :: &
       &0.60928, 0.60928, 0.63787, 0.73192, 0.73192,&
       &0.63965, 0.63965, 0.74594, 0.74594, 0.66815,&
       &0.66815, 0.66815, 0.66815, 0.64614, 0.64614,&
       &0.64614, 0.64614, 0.68908, 0.68908, 0.68908,&
       &0.68908, 0.68908, 0.68908, 0.73976, 0.62169,&
       &0.62169, 0.62169, 0.66929, 0.82798, 0.82798,&
       &0.82798, 0.74808, 0.75819, 0.75819, 0.75819,&
       &0.75819, 0.75819, 0.75819, 0.75819, 0.75819,&
       &0.63415, 0.73467, 0.69750, 0.69474, 0.69474,&
       &0.69474, 0.60740, 0.60699, 0.60699, 0.56874,&
       &0.54465, 0.60603, 0.69062, 0.69062, 0.69062,&
       &0.69062, 0.60748, 0.60748, 0.54283, 0.72515,&
       &0.72515, 0.72515, 0.69062, 0.72515, 0.72515,&
       &0.72515, 0.72515, 0.77412, 0.63500, 0.77412,&
       &0.77412, 0.77412, 0.68493, 0.77412, 0.77412,&
       &0.77412, 0.77412, 0.80347, 0.80347, 0.80347,&
       &0.80347, 0.80347, 0.80347, 0.80347, 0.68013,&
       &0.68013, 0.68013, 0.68013, 0.68013, 0.74594,&
       &0.68111, 0.68013, 0.68013, 0.68013, 0.68013,&
       &0.68013]


  !     DATA STATEMENTS FOR VARIABLES IN VARCOM COMMON BLOCK IN THE
  !     FOLLOWING DATA STATEMENTS, DF IS USED FOR OT, AND WF FOR RC

  real, parameter :: BLKDAT_HT1_CS(MAXSP_CS) = [real :: &
       &4.4718,   4.0374,   4.6271,   4.4718,   4.6897,   4.0374,&
       &4.6090,   4.5018,   4.5018,   4.3802,   4.4334,   4.4330,&
       &4.3802,   4.5128,   4.5128,   4.5128,   4.5128,   4.5128,&
       &4.5128,   4.5128,   4.5128,   4.5128,   4.5128,   4.4772,&
       &4.6155,   4.4819,   4.4819,   4.9396,   4.3379,   4.5018,&
       &4.5991,   4.3286,   4.6008,   4.5128,   4.4207,   4.5992,&
       &4.3744,   4.3744,   4.6238,   4.3744,   4.6892,   4.5820,&
       &4.4834,   4.4819,   4.5959,   4.6155,   4.5463,   4.5202,&
       &4.5142,   4.4747,   4.5225,   3.9191,   4.3420,   4.7342,&
       &4.5225,   4.6135,   4.2496,   4.2496,   4.4618,   4.5225,&
       &4.7342,   4.4618,   4.5710,   4.5577,   4.5225,   4.9396,&
       &4.6106,   4.5463,   4.3383,   4.5820,   4.9396,   4.4207,&
       &4.3734,   4.5959,   4.5959,   4.5128,   4.4299,   4.3379,&
       &4.6355,   4.6171,   4.4388,   4.5920,   4.4911,   4.4911,&
       &4.4207,   4.0322,   3.7512,   3.7301,   4.4207,   4.4772,&
       &4.0322,   4.6067,   4.3609,   3.9613,   4.0322,   4.1352]

  real, parameter :: BLKDAT_HT2_CS(MAXSP_CS) = [real :: &
       &-5.0078,  -4.2964,  -6.4095,  -5.0078,  -6.8801,  -4.2964,&
       &-6.1896,  -5.6123,  -5.6123,  -4.7903,  -4.5709,  -4.5383,&
       &-4.7903,  -4.9918,  -4.9918,  -4.9918,  -4.9918,  -4.9918,&
       &-4.9918,  -4.9918,  -4.9918,  -4.9918,  -4.9918,  -4.7206,&
       &-6.2945,  -4.5314,  -4.5314,  -8.1838,  -3.8214,  -5.6123,&
       &-6.6706,  -4.0922,  -7.2732,  -4.9918,  -5.1435,  -7.7428,&
       &-4.5257,  -4.5257,  -7.4847,  -4.5257,  -4.9605,  -5.0903,&
       &-4.5431,  -4.5314,  -6.4497,  -6.2945,  -5.2287,  -4.8896,&
       &-5.2205,  -4.8698,  -4.9401,  -4.3503,  -5.1193,  -6.2674,&
       &-4.9401,  -5.7613,  -4.8061,  -4.8061,  -4.8786,  -4.9401,&
       &-6.2674,  -4.8786,  -6.0922,  -4.9595,  -4.9401,  -8.1838,&
       &-5.4380,  -5.2287,  -4.5018,  -5.0903,  -8.1838,  -5.1435,&
       &-5.3135,  -6.4497,  -6.4497,  -4.9918,  -4.9920,  -3.8214,&
       &-5.2776,  -6.2684,  -4.0872,  -5.1719,  -5.7928,  -5.7928,&
       &-5.1435,  -3.0833,  -2.5539,  -2.7758,  -5.1435,  -4.7206,&
       &-3.0833,  -5.2030,  -4.1423,  -3.1993,  -3.0833,  -3.7450]

  ! EC: native initialization tables.

  !  SPECIES LIST FOR EAST CASCADES VARIANT.

  !   1 = WESTERN WHITE PINE      (WP)    PINUS MONTICOLA
  !   2 = WESTERN LARCH           (WL)    LARIX OCCIDENTALIS
  !   3 = DOUGLAS-FIR             (DF)    PSEUDOTSUGA MENZIESII
  !   4 = PACIFIC SILVER FIR      (SF)    ABIES AMABILIS
  !   5 = WESTERN REDCEDAR        (RC)    THUJA PLICATA
  !   6 = GRAND FIR               (GF)    ABIES GRANDIS
  !   7 = LODGEPOLE PINE          (LP)    PINUS CONTORTA
  !   8 = ENGELMANN SPRUCE        (ES)    PICEA ENGELMANNII
  !   9 = SUBALPINE FIR           (AF)    ABIES LASIOCARPA
  !  10 = PONDEROSA PINE          (PP)    PINUS PONDEROSA
  !  11 = WESTERN HEMLOCK         (WH)    TSUGA HETEROPHYLLA
  !  12 = MOUNTAIN HEMLOCK        (MH)    TSUGA MERTENSIANA
  !  13 = PACIFIC YEW             (PY)    TAXUS BREVIFOLIA
  !  14 = WHITEBARK PINE          (WB)    PINUS ALBICAULIS
  !  15 = NOBLE FIR               (NF)    ABIES PROCERA
  !  16 = WHITE FIR               (WF)    ABIES CONCOLOR
  !  17 = SUBALPINE LARCH         (LL)    LARIX LYALLII
  !  18 = ALASKA CEDAR            (YC)    CALLITROPSIS NOOTKATENSIS
  !  19 = WESTERN JUNIPER         (WJ)    JUNIPERUS OCCIDENTALIS
  !  20 = BIGLEAF MAPLE           (BM)    ACER MACROPHYLLUM
  !  21 = VINE MAPLE              (VN)    ACER CIRCINATUM
  !  22 = RED ALDER               (RA)    ALNUS RUBRA
  !  23 = PAPER BIRCH             (PB)    BETULA PAPYRIFERA
  !  24 = GIANT CHINQUAPIN        (GC)    CHRYSOLEPIS CHRYSOPHYLLA var.
  !                                       CHRYSOPHYLLA
  !  25 = PACIFIC DOGWOOD         (DG)    CORNUS NUTTALLII
  !  26 = QUAKING ASPEN           (AS)    POPULUS TREMULOIDES
  !  27 = BLACK COTTONWOOD        (CW)    POPULUS BALSAMIFERA var.
  !                                       TRICHOCARPA
  !  28 = OREGON WHITE OAK        (WO)    QUERCUS GARRYANA
  !  29 = PLUM                    (PL)    PRUNUS
  !  30 = WILLOW                  (WI)    SALIX
  !  31 = OTHER SOFTWOOD          (OS)
  !  32 = OTHER HARDWOOD          (OH)

  !  SURROGATE EQUATION ASSIGNMENT:

  !  FROM THE EC VARIANT:
  !      USE 6(GF) FOR 16(WF)
  !      USE OLD 11(OT) FOR NEW 12(MH) AND 31(OS)

  !  FROM THE WC VARIANT:
  !      USE 19(WH) FOR 11(WH)
  !      USE 33(PY) FOR 13(PY)
  !      USE 31(WB) FOR 14(WB)
  !      USE  7(NF) FOR 15(NF)
  !      USE 30(LL) FOR 17(LL)
  !      USE  8(YC) FOR 18(YC)
  !      USE 29(WJ) FOR 19(WJ)
  !      USE 21(BM) FOR 20(BM) AND 21(VN)
  !      USE 22(RA) FOR 22(RA)
  !      USE 24(PB) FOR 23(PB)
  !      USE 25(GC) FOR 24(GC)
  !      USE 34(DG) FOR 25(DG)
  !      USE 26(AS) FOR 26(AS) AND 32(OH)
  !      USE 27(CW) FOR 27(CW)
  !      USE 28(WO) FOR 28(WO)
  !      USE 36(CH) FOR 29(PL)
  !      USE 37(WI) FOR 30(WI)

  !     TYPE DECLARATIONS AND COMMON STATEMENT FOR CONTROL VARIABLES.

  real, parameter :: BLKDAT_BKRAT_EC(MAXSP_EC) = [real :: &
       &0.,    0.,    0.,    0.,    0.,&
       &0.,    0.,    0.,    0.,    0.,&
       &0.,    0.,    0.,    0.,    0.,&
       &0.,    0.,    0.,    0.,    0.,&
       &0.,    0.,    0.,    0.,    0.,&
       &0.,    0.,    0.,    0.,    0.,&
       &0.,    0.]

  real, parameter :: BLKDAT_COR2_EC(MAXSP) = [real :: &
       &spread(1.,1,(MAXSP))]

  real, parameter :: BLKDAT_HCOR2_EC(MAXSP) = [real :: &
       &spread(1.,1,(MAXSP))]

  real, parameter :: BLKDAT_RCOR2_EC(MAXSP) = [real :: &
       &spread(1.0,1,(MAXSP))]


  !   COMMON STATEMENT FOR ESCOMN VARIABLE

  real, parameter :: BLKDAT_XMIN_EC(MAXSP_EC) = [real :: &
       &1.0, 1.0, 1.0, 0.5, 0.5, 0.5, 1.0, 0.5, 0.5, 1.0,&
       &1.0, 0.5, 1.0, 1.0, 1.0, 0.5, 1.5, 1.0, 1.0, 1.0,&
       &1.0, 1.0, 1.0, 1.0, 1.0, 1.0, 1.0, 1.0, 1.0, 1.0,&
       &0.5, 1.0]

  real, parameter :: BLKDAT_DBHMID_EC(NDBHCL) = [real :: &
       &1.0,3.0,5.0,7.0,9.0,12.0,16.0,20.0,24.0,28.0]

  integer, parameter :: BLKDAT_ISPSPE_EC(NSPSPE_EC) = [integer :: &
       &20,21,22,23,24,25,26,27,28,29,30]

  real, parameter :: BLKDAT_BNORML_EC(20) = [real :: &
       &spread(1.0,1,3),1.046,1.093,1.139,1.186,1.232,1.278,1.325,&
       &1.371,1.418,1.464,1.510,1.557,1.603,1.649,1.696,1.742,1.789]

  real, parameter :: BLKDAT_HHTMAX_EC(MAXSP_EC) = [real :: &
       &23.0, 27.0, 21.0, 21.0, 22.0, 20.0, 24.0, 18.0, 18.0, 17.0,&
       &20.0, 22.0, 20.0, 20.0, 20.0, 20.0, 20.0, 20.0, 20.0, 20.0,&
       &20.0, 50.0, 20.0, 20.0, 20.0, 20.0, 20.0, 20.0, 20.0, 20.0,&
       &22.0, 20.0]

  integer, parameter :: BLKDAT_IFORCD_EC(MXFRCDS_EC) = [integer :: &
       &103,104,105,106,621,110,113,114,116,117,&
       &118,109,111,112,412,402,108,102,115,  0]

  integer, parameter :: BLKDAT_IFORST_EC(MXFRCDS_EC) = [integer :: &
       &3,  4,  5,  4,  7, 10,  4, 14, 16, 17,&
       &4,  9, 11, 12, 19, 20, 11,  9, 12,  4]


  !     OCURHT ZEROES OUT PROBABILITIES WHICH CANNOT OCCUR BY DEFINITION.
  !     DIMENSIONED AT (16,MAXSP) WHERE THE FIRST INDEX IS A HABITAT TYPE.
  !     NONE OF THE SPECIES IN THIS VARIANT HAVE NATURAL REGEN.

  real, parameter :: BLKDAT_OCURHT_EC(16,MAXSP_EC) = reshape([real :: &
       &spread(0.0,1,16), spread(0.0,1,16), spread(0.0,1,16), spread(0.0,1,16), spread(0.0,1,16),&
       &spread(0.0,1,16), spread(0.0,1,16), spread(0.0,1,16), spread(0.0,1,16), spread(0.0,1,16),&
       &spread(0.0,1,16), spread(0.0,1,16), spread(0.0,1,16), spread(0.0,1,16), spread(0.0,1,16),&
       &spread(0.0,1,16), spread(0.0,1,16), spread(0.0,1,16), spread(0.0,1,16), spread(0.0,1,16),&
       &spread(0.0,1,16), spread(0.0,1,16), spread(0.0,1,16), spread(0.0,1,16), spread(0.0,1,16),&
       &spread(0.0,1,16), spread(0.0,1,16), spread(0.0,1,16), spread(0.0,1,16), spread(0.0,1,16),&
       &spread(0.0,1,16), spread(0.0,1,16)], [16,MAXSP_EC])


  !     OCURNF ZEROES OUT PROBABILITIES ON NATIONAL FORESTS BY SPECIES.
  !     DIMENSIONED AT (20,MAXSP) WHERE THE FIRST INDEX IS A NATIONAL FOREST.
  !     NONE OF THE SPECIES IN THIS VARIANT HAVE NATURAL REGEN.

  real, parameter :: BLKDAT_OCURNF_EC(20,MAXSP_EC) = reshape([real :: &
       &spread(0.0,1,20), spread(0.0,1,20), spread(0.0,1,20), spread(0.0,1,20), spread(0.0,1,20),&
       &spread(0.0,1,20), spread(0.0,1,20), spread(0.0,1,20), spread(0.0,1,20), spread(0.0,1,20),&
       &spread(0.0,1,20), spread(0.0,1,20), spread(0.0,1,20), spread(0.0,1,20), spread(0.0,1,20),&
       &spread(0.0,1,20), spread(0.0,1,20), spread(0.0,1,20), spread(0.0,1,20), spread(0.0,1,20),&
       &spread(0.0,1,20), spread(0.0,1,20), spread(0.0,1,20), spread(0.0,1,20), spread(0.0,1,20),&
       &spread(0.0,1,20), spread(0.0,1,20), spread(0.0,1,20), spread(0.0,1,20), spread(0.0,1,20),&
       &spread(0.0,1,20), spread(0.0,1,20)], [20,MAXSP_EC])

  integer, parameter :: BLKDAT_JTYPE_EC(122) = [integer :: &
       &130,170,250,260,280,290,310,320,330,420,&
       &470,510,520,530,540,550,570,610,620,640,&
       &660,670,680,690,710,720,730,830,850,999,spread(0,1,92)]

  character(len=4), parameter :: BLKDAT_NSP_EC(MAXSP_EC,3) = reshape([character(len=4) :: &
       &'WP1','WL1','DF1','SF1','RC1','GF1','LP1','ES1','AF1','PP1',&
       &'WH1','MH1','PY1','WB1','NF1','WF1','LL1','YC1','WJ1','BM1',&
       &'VN1','RA1','PB1','GC1','DG1','AS1','CW1','WO1','PL1','WI1',&
       &'OS1','OH1',&
       &'WP2','WL2','DF2','SF2','RC2','GF2','LP2','ES2','AF2','PP2',&
       &'WH2','MH2','PY2','WB2','NF2','WF2','LL2','YC2','WJ2','BM2',&
       &'VN2','RA2','PB2','GC2','DG2','AS2','CW2','WO2','PL2','WI2',&
       &'OS2','OH2',&
       &'WP3','WL3','DF3','SF3','RC3','GF3','LP3','ES3','AF3','PP3',&
       &'WH3','MH3','PY3','WB3','NF3','WF3','LL3','YC3','WJ3','BM3',&
       &'VN3','RA3','PB3','GC3','DG3','AS3','CW3','WO3','PL3','WI3',&
       &'OS3','OH3'], [MAXSP_EC,3])


  !   COMMON STATEMENT FOR COEFFS VARIABLES

  !   HT1 AND HT2 ARE HEIGHT DUBBING COEFFICIENTS FOR TREES 5.0" DBH
  !   AND LARGER FOR SPECIES USING EQUATIONS FROM WC.

  real, parameter :: BLKDAT_HT1_EC(MAXSP_EC) = [real :: &
       &5.035,    4.961,   4.920,   5.032,   4.896,&
       &5.032,    4.854,   4.948,   4.834,   4.884,&
       &5.298,   3.9715,   5.188,   5.188,   5.327,&
       &5.032,    5.188,   5.143,   5.152,   4.700,&
       &4.700,    4.886,   5.152,   5.152,   5.152,&
       &5.152,    5.152,   5.152,   5.152,   5.152,&
       &3.9715,    5.152]

  real, parameter :: BLKDAT_HT2_EC(MAXSP_EC) = [real :: &
       &-10.674,   -8.247,  -9.003, -10.482,  -8.391,&
       &-10.482,   -8.296,  -9.041,  -9.042,  -9.741,&
       &-13.240,  -6.7145, -13.801, -13.801, -15.450,&
       &-10.482,  -13.801, -13.497, -13.576,  -6.326,&
       &-6.326,   -8.792, -13.576, -13.576, -13.576,&
       &-13.576,  -13.576, -13.576, -13.576, -13.576,&
       &-6.7145,  -13.576]

  real, parameter :: BLKDAT_SIGMAR_EC(MAXSP_EC) = [real :: &
       &0.5086,   0.3340,  0.3420,  0.4320,  0.5500,&
       &0.3890,   0.3060,  0.3970,  0.4690,  0.3660,&
       &0.4104,   0.3220,  0.4842,  0.4842,  0.4275,&
       &0.3890,   0.4842,  0.3931,  0.5357,  0.5107,&
       &0.5107,   0.7487,  0.5357,  0.5357,  0.5357,&
       &0.5357,   0.5357,   0.236,  0.5357,  0.5357,&
       &0.3220,   0.5357]


  !   DATA STATEMENTS FOR VARIABLES IN VARCOM COMMON BLOCK

  !   HTT1 IS USED TO STORE THE HEIGHT DUBBING COEFFICIENTS FOR TREES
  !   LESS THAN 5.0" DBH FOR SPECIES USING EQUATIONS FROM WC.
  !   DIMENSIONED AT (MAXSP,9)

  real, parameter :: BLKDAT_HTT1_EC(MAXSP_EC,9) = reshape([real :: &
!   HTT1(ISPC,1) IS USED TO STORE THE CONSTANT COEFFICIENT.

       &spread(0.0,1,10),&
       &1.3608,    0.0, 1.5907, 1.5907, 1.7100,&
       &0.0, 1.5907, 1.5907, 0.0994, 0.0994,&
       &0.0994, 0.0994, 0.0994, 0.0994, 0.0994,&
       &0.0994, 0.0994, 0.0994, 0.0994, 0.0994,&
       &0.0, 0.0994,&

       !   HTT1(ISPC,2) IS USED TO STORE THE DBH COEFFICIENT.

       &spread(0.0,1,10),&
       &0.6151,    0.0, 0.3040, 0.3040, 0.2943,&
       &0.0, 0.3040, 0.3040, 4.9767, 4.9767,&
       &4.9767, 4.9767, 4.9767, 4.9767, 4.9767,&
       &4.9767, 4.9767, 4.9767, 4.9767, 4.9767,&
       &0.0, 4.9767,&

       !   HTT1(ISPC,3) IS USED TO STORE THE CR COEFFICIENT.

       &spread(0.0,1,32),&

       !   HTT1(ISPC,4) IS USED TO STORE THE DBH SQUARED COEFFICIENT.

       &spread(0.0,1,10),&
       &-0.0442,     0.,     0.,     0.,     0.,&
       &spread(0.0,1,17),&

       !   HTT1(ISPC,5) IS USED TO STORE THE DUMMY VARIABLE FOR
       !   MANAGED/UNMANAGED STANDS.

       &spread(0.0,1,10),&
       &0.0829,    0.0,    0.0,    0.0, 0.1054,&
       &spread(0.0,1,17),&

       !   HTT1(ISPC,6) THRU HTT1(ISPC,9) ARE NOT USED. SET TO 0.0

       &spread(0.0,1,128)], [MAXSP_EC,9])

  ! EM: native initialization tables.

  !  SPECIES ORDER:
  !   1=WB,  2=WL,  3=DF,  4=LM,  5=LL,  6=RM,  7=LP,  8=ES,
  !   9=AF, 10=PP, 11=GA, 12=AS, 13=CW, 14=BA, 15=PW, 16=NC,
  !  17=PB, 18=OS, 19=OH

  !  SPECIES EXPANSION
  !  LM USES IE LM (ORIGINALLY FROM TT VARIANT)
  !  LL USES IE AF (ORIGINALLY FROM NI VARIANT)
  !  RM USES IE JU (ORIGINALLY FROM UT VARIANT)
  !  AS,PB USE IE AS (ORIGINALLY FROM UT VARIANT)
  !  GA,CW,BA,PW,NC,OH USE IE CO (ORIGINALLY FROM CR VARIANT)

  !    AL COMMON                FIA SCIENTIFIC
  !  # CD NAME                  CD  NAME

  !  1 WB WHITEBARK PINE        101 PINUS ALBICALA (WB FROM EM11)
  !  2 WL WESTERN LARCH         073 LARIX OCCIDENTALIS (WL FROM EM11)
  !  3 DF DOUGLAS-FIR           202 PSEUDOTSUGA MENZIESII (DF FROM EM11)
  !  4 LM LIMBER PINE           113 PINUS FLEXILIS (LM FROM TT)
  !  5 LL SUBALPINE LARCH       072 LARIX LYALLII (AF FROM IE)
  !  6 RM ROCKY MTN JUNIPER     066 JUNIPERUS SCOPULORUM (WJ FROM UT)
  !  7 LP LODGEPOLE PINE        108 PINUS CONTORTA (LP FROM EM11)
  !  8 ES ENGELMANN SPRUCE      093 PICEA ENGELMANNII (ES FROM EM11)
  !  9 AF SUBALPINE FIR         019 ABIES LASIOCARPA (AF FROM EM11)
  ! 10 PP PONDEROSA PINE        122 PINUS PONDEROSA (PP FROM EM11)
  ! 11 GA GREEN ASH             544 FRAXINUS PENNSYLVANICA (CO FROM IE)
  ! 12 AS QUAKING ASPEN         746 POPULUS TREMULOIDES (AS FROM UT)
  ! 13 CW BLACK COTTONWOOD      747 POPULUS BALSAMIFERA SSP.
  !                                 TRICHOCARPA (CO FROM CR)
  ! 14 BA BALSAM POPLAR         741 POPULUS BALSAMIFERA (CO FROM CR)
  ! 15 PW PLAINS COTTONWOOD     745 POPULUS DELTOIDES SSP. MONOLIFERA
  !                                 (CO FROM CR)
  ! 16 NC NARROWLEAF COTTONWOOD 749 POPULUS ANGUSTIFOLIA (CO FROM CR)
  ! 17 PB PAPER BIRCH           375 BETULA PAPYRIFERA (AS FROM UT)
  ! 18 OS OTHER SOFTWOOD        299                   (WB FROM EM11)
  ! 19 OH OTHER HARDWOOD        998                   (CO FROM CR)

  real, parameter :: BLKDAT_BKRAT_EM(MAXSP) = [real :: &
       &spread(0.,1,(MAXSP))]


  !     TYPE DECLARATIONS AND COMMON STATEMENT FOR CONTROL VARIABLES.

  real, parameter :: BLKDAT_COR2_EM(MAXSP) = [real :: &
       &spread(1.,1,(MAXSP))]

  real, parameter :: BLKDAT_HCOR2_EM(MAXSP) = [real :: &
       &spread(1.,1,(MAXSP))]

  real, parameter :: BLKDAT_RCOR2_EM(MAXSP) = [real :: &
       &spread(1.,1,(MAXSP))]


  !   COMMON STATEMENT FOR ESCOMN VARIABLE

  real, parameter :: BLKDAT_XMIN_EM(MAXSP_EM) = [real :: &
       &1.0, 1.0, 1.0, 1.0, 0.5, 0.5, 1.0, 0.5, 0.5, 1.0, 3.0,&
       &6.0, 3.0, 3.0, 3.0, 3.0, 6.0, 0.5, 3.0]

  real, parameter :: BLKDAT_DBHMID_EM(NDBHCL) = [real :: &
       &1.0,3.0,5.0,7.0,9.0,12.0,16.0,20.0,24.0,28.0]

  integer, parameter :: BLKDAT_ISPSPE_EM(NSPSPE_EM) = [integer :: &
       &11, 12, 13, 14, 15, 16, 17]

  real, parameter :: BLKDAT_BNORML_EM(20) = [real :: &
       &spread(1.0,1,3),1.046,1.093,1.139,1.186,1.232,1.278,1.325,&
       &1.371,1.418,1.464,1.510,1.557,1.603,1.649,1.696,1.742,1.789]

  real, parameter :: BLKDAT_HHTMAX_EM(MAXSP_EM) = [real :: &
       &23.0, 27.0, 21.0, 27.0, 18.0,  6.0, 24.0, 18.0, 18.0,&
       &17.0, 16.0, 16.0, 16.0, 16.0, 16.0, 16.0, 16.0, 22.0, 16.0]

  integer, parameter :: BLKDAT_IFORCD_EM(MXFRCDS_EM) = [integer :: &
       &103,104,105,106,621,110,113,114,116,117,&
       &118,109,111,112,412,402,108,102,115,  0]

  integer, parameter :: BLKDAT_IFORST_EM(MXFRCDS_EM) = [integer :: &
       &3,  4,  5,  4,  7, 10,  4, 14, 16, 17,&
       &4,  9, 11, 12, 19, 20, 11,  9, 12,  4]


  !     OCURHT ZEROES OUT PROBABILITIES WHICH CANNOT OCCUR BY DEFINITION.
  !     (DIMENSIONED 16,MAXSP WITH THE 16 BEING THE HABITAT TYPE GROUP
  !      AS SHOWN IN TABLE 3, PG 6, GTR INT-279)

  real, parameter :: BLKDAT_OCURHT_EM(16,MAXSP_EM) = reshape([real :: &
       &0., 0., 0., 0., 1., 1., 1., 1., 1., 1., 0., 1., 1., 0., 1., 0.,&
       &1., 1., 1., 1., 1., 1., 1., 1., 1., 1., 1., 1., 1., 0., 1., 0.,&
       &1., 1., 1., 1., 1., 1., 1., 1., 1., 1., 1., 1., 1., 1., 1., 0.,&
       &0., 0., 0., 0., 0., 0., 0., 0., 0., 0., 0., 0., 0., 0., 0., 0.,&
       &0., 0., 0., 0., 0., 0., 0., 0., 0., 0., 0., 0., 0., 0., 0., 0.,&
       &0., 0., 0., 0., 0., 0., 0., 0., 0., 0., 0., 0., 0., 0., 0., 0.,&
       &1., 1., 1., 1., 1., 1., 1., 1., 1., 1., 1., 1., 1., 1., 1., 1.,&
       &0., 0., 0., 0., 1., 1., 1., 1., 1., 1., 1., 1., 1., 1., 1., 1.,&
       &0., 0., 0., 0., 1., 1., 1., 0., 1., 1., 1., 1., 1., 1., 1., 1.,&
       &1., 1., 1., 1., 1., 1., 1., 1., 1., 0., 0., 0., 0., 0., 0., 0.,&
       &0., 0., 0., 0., 0., 0., 0., 0., 0., 0., 0., 0., 0., 0., 0., 0.,&
       &0., 0., 0., 0., 0., 0., 0., 0., 0., 0., 0., 0., 0., 0., 0., 0.,&
       &0., 0., 0., 0., 0., 0., 0., 0., 0., 0., 0., 0., 0., 0., 0., 0.,&
       &0., 0., 0., 0., 0., 0., 0., 0., 0., 0., 0., 0., 0., 0., 0., 0.,&
       &0., 0., 0., 0., 0., 0., 0., 0., 0., 0., 0., 0., 0., 0., 0., 0.,&
       &0., 0., 0., 0., 0., 0., 0., 0., 0., 0., 0., 0., 0., 0., 0., 0.,&
       &0., 0., 0., 0., 0., 0., 0., 0., 0., 0., 0., 0., 0., 0., 0., 0.,&
       &0., 0., 0., 0., 0., 0., 0., 0., 0., 0., 0., 0., 0., 0., 0., 0.,&
       &0., 0., 0., 0., 0., 0., 0., 0., 0., 0., 0., 0., 0., 0., 0., 0.], [16,MAXSP_EM])


  !     OCURNF ZEROES OUT PROBABILITIES ON NATIONAL FORESTS BY SPECIES.
  !     (DIMENSIONED 20,MAXSP WITH THE 20 BEING 20 FOREST CODES SHOWN
  !      IN ARRAY IFORCD ABOVE AND MAPPED AS SHOWN IN ARRAY IFORST)

  real, parameter :: BLKDAT_OCURNF_EM(20,MAXSP_EM) = reshape([real :: &
       &0.,0.,0.,1.,1.,0.,1.,0.,0.,1.,0.,0.,0.,1.,0.,1.,0.,0.,0.,0.,&
       &0.,0.,1.,1.,1.,0.,1.,0.,1.,1.,0.,0.,0.,1.,0.,1.,1.,0.,1.,0.,&
       &0.,0.,1.,1.,1.,0.,1.,0.,1.,1.,1.,1.,0.,1.,0.,1.,1.,0.,1.,1.,&
       &0.,0.,0.,0.,0.,0.,0.,0.,0.,0.,0.,0.,0.,0.,0.,0.,0.,0.,0.,0.,&
       &0.,0.,0.,0.,0.,0.,0.,0.,0.,0.,0.,0.,0.,0.,0.,0.,0.,0.,0.,0.,&
       &0.,0.,0.,0.,0.,0.,0.,0.,0.,0.,0.,0.,0.,0.,0.,0.,0.,0.,0.,0.,&
       &0.,0.,1.,1.,1.,0.,1.,0.,1.,1.,1.,1.,0.,1.,0.,1.,1.,0.,1.,1.,&
       &0.,0.,1.,1.,1.,0.,1.,0.,1.,1.,1.,1.,0.,1.,0.,1.,1.,0.,1.,1.,&
       &0.,0.,1.,1.,1.,0.,1.,0.,1.,1.,1.,1.,0.,1.,0.,1.,1.,0.,1.,1.,&
       &0.,0.,1.,1.,1.,0.,1.,0.,1.,0.,0.,0.,0.,1.,0.,1.,1.,0.,1.,1.,&
       &0.,0.,0.,0.,0.,0.,0.,0.,0.,0.,0.,0.,0.,0.,0.,0.,0.,0.,0.,0.,&
       &0.,0.,0.,0.,0.,0.,0.,0.,0.,0.,0.,0.,0.,0.,0.,0.,0.,0.,0.,0.,&
       &0.,0.,0.,0.,0.,0.,0.,0.,0.,0.,0.,0.,0.,0.,0.,0.,0.,0.,0.,0.,&
       &0.,0.,0.,0.,0.,0.,0.,0.,0.,0.,0.,0.,0.,0.,0.,0.,0.,0.,0.,0.,&
       &0.,0.,0.,0.,0.,0.,0.,0.,0.,0.,0.,0.,0.,0.,0.,0.,0.,0.,0.,0.,&
       &0.,0.,0.,0.,0.,0.,0.,0.,0.,0.,0.,0.,0.,0.,0.,0.,0.,0.,0.,0.,&
       &0.,0.,0.,0.,0.,0.,0.,0.,0.,0.,0.,0.,0.,0.,0.,0.,0.,0.,0.,0.,&
       &0.,0.,0.,0.,0.,0.,0.,0.,0.,0.,0.,0.,0.,0.,0.,0.,0.,0.,0.,0.,&
       &0.,0.,0.,0.,0.,0.,0.,0.,0.,0.,0.,0.,0.,0.,0.,0.,0.,0.,0.,0.], [20,MAXSP_EM])

  integer, parameter :: BLKDAT_JTYPE_EM(122) = [integer :: &
       &10, 65, 70, 74, 79, 91, 92, 93, 95,100,&
       &110,120,130,140,141,161,170,171,172,180,&
       &181,182,200,210,220,221,230,250,260,261,&
       &262,280,281,282,283,290,291,292,293,310,&
       &311,312,313,315,320,321,322,323,330,331,&
       &332,340,350,360,370,371,400,410,430,440,&
       &450,460,461,470,480,591,610,620,624,625,&
       &630,632,640,641,642,650,651,653,654,655,&
       &660,661,662,663,670,674,690,691,692,700,&
       &710,720,730,731,732,733,740,750,751,770,&
       &780,790,791,792,810,820,830,832,850,860,&
       &870,900,910,920,930,940,950,999,spread(0,1,4)]

  character(len=4), parameter :: BLKDAT_NSP_EM(MAXSP_EM,3) = reshape([character(len=4) :: &
       &'WB1','WL1','DF1','LM1','LL1','RM1','LP1','ES1','AF1',&
       &'PP1','GA1','AS1','CW1','BA1','PW1','NC1','PB1','OS1','OH1',&
       &'WB2','WL2','DF2','LM2','LL2','RM2','LP2','ES2','AF1',&
       &'PP2','GA2','AS2','CW2','BA2','PW2','NC2','PB2','OS2','OH2',&
       &'WB3','WL3','DF3','LM3','LL3','RM3','LP3','ES3','AF3',&
       &'PP3','GA3','AS3','CW3','BA3','PW3','NC3','PB3','OS3','OH3'], [MAXSP_EM,3])


  !  COMMON STATEMENT FOR COEFFS VARIABLES

  real, parameter :: BLKDAT_HT1_EM(MAXSP_EM) = [real :: &
       &4.1539, 4.1539, 4.4161, 4.1920, 4.76537,    3.2, 4.5356, 4.7537,&
       &4.5788, 4.414,  4.4421, 4.4421,  4.4421, 4.4421, 4.4421, 4.4421,&
       &4.4421, 4.1539, 4.4421]

  real, parameter :: BLKDAT_HT2_EM(MAXSP_EM) = [real :: &
       &-4.212, -4.212, -6.962,-5.1651,-7.61062,   -5.0, -5.692, -8.356,&
       &-7.138, -8.907,-6.5405,-6.5405, -6.5405,-6.5405,-6.5405,-6.5405,&
       &-6.5405, -4.212,-6.5405]

  real, parameter :: BLKDAT_SIGMAR_EM(MAXSP_EM) = [real :: &
       &0.11645, 0.11645, 0.14465, 0.4671,  0.4345,  0.2,     0.14465,&
       &0.15850, 0.14465, 0.13420, 0.2,     0.3750,  0.2,     0.2,&
       &0.2,     0.2,     0.3750,  0.11645, 0.2]


  !   DATA STATEMENTS FOR VARIABLES IN VARCOM COMMON BLOCK

  real, parameter :: BLKDAT_B0ACCF_EM(MAXSP_EM) = [real :: &
       &1.17527,1.17527,-4.35709,spread(0.0,1,3),-0.90086,-0.55052,&
       &-4.35709,0.405,spread(0.0,1,7),1.17527,0.0]

  real, parameter :: BLKDAT_B1ACCF_EM(MAXSP_EM) = [real :: &
       &-0.42124,-0.42124,0.67307,spread(0.0,1,3),0.16996,-0.02858,&
       &0.67307,0.,spread(0.0,1,7),-0.42124,0.0]

  real, parameter :: BLKDAT_B0BCCF_EM(MAXSP_EM) = [real :: &
       &-2.56002,-2.56002,-2.49682,spread(0.0,1,3),-1.50963,-2.26007,&
       &-2.49682,-1.50963,spread(0.0,1,7),-2.56002,0.0]

  real, parameter :: BLKDAT_B1BCCF_EM(MAXSP_EM) = [real :: &
       &-0.58642,-0.58642,-0.51938,spread(0.0,1,3),-0.61825,-0.67115,&
       &-0.51938,-0.61825,spread(0.0,1,7),-0.58642,0.0]

  real, parameter :: BLKDAT_B0ASTD_EM(MAXSP_EM) = [real :: &
       &1.08720,1.08720,1.13785,spread(0.0,1,3),1.00749,1.09730,1.13785,&
       &0.57707,spread(0.0,1,7),1.08720,0.0]

  real, parameter :: BLKDAT_B1BSTD_EM(MAXSP_EM) = [real :: &
       &-0.00230,-0.00230,-0.00185,spread(0.0,1,3),-0.00435,-0.00130,&
       &-0.00185,0.00055,spread(0.0,1,7),-0.00230,0.0]

  ! IE: native initialization tables.
  real, parameter :: BLKDAT_BKRAT_IE(MAXSP) = [real :: &
       &spread(0.,1,(MAXSP))]

  real, parameter :: BLKDAT_COR2_IE(MAXSP) = [real :: &
       &spread(1.,1,(MAXSP))]

  real, parameter :: BLKDAT_HCOR2_IE(MAXSP) = [real :: &
       &spread(1.,1,(MAXSP))]

  real, parameter :: BLKDAT_RCOR2_IE(MAXSP) = [real :: &
       &spread(1.0,1,(MAXSP))]


  !   COMMON STATEMENT FOR ESCOMN VARIABLE

  real, parameter :: BLKDAT_XMIN_IE(MAXSP_IE) = [real :: &
       &1.0, 1.0, 1.0, 0.5, 0.5, 0.5, 1.0, 0.5, 0.5, 1.0, 0.5,&
       &1.0, 1.0, 0.5, 0.5, 0.5, 1.0, 6.0, 3.0, 6.0, 6.0, 3.0, 0.5]

  real, parameter :: BLKDAT_DBHMID_IE(NDBHCL) = [real :: &
       &1.0,3.0,5.0,7.0,9.0,12.0,16.0,20.0,24.0,28.0]

  integer, parameter :: BLKDAT_ISPSPE_IE(NSPSPE_IE) = [integer :: &
       &17,18,19,20,21]

  real, parameter :: BLKDAT_BNORML_IE(20) = [real :: &
       &spread(1.0,1,3),1.046,1.093,1.139,1.186,1.232,&
       &1.278,1.325,1.371,1.418,1.464,1.510,1.557,1.603,1.649,1.696,&
       &1.742,1.789]

  real, parameter :: BLKDAT_HHTMAX_IE(MAXSP_IE) = [real :: &
       &23.0, 27.0, spread(21.0,1,2), 22.0, 20.0, 24.0, spread(18.0,1,2), 17.0, 22.0,&
       &spread(27.0,1,2), 18.0, spread(6.0,1,2), 27.0, spread(16.0,1,5), 22.0]

  integer, parameter :: BLKDAT_IFORCD_IE(MXFRCDS_IE) = [integer :: &
       &103,104,105,106,621,110,113,114,116,117,&
       &118,109,111,112,412,402,108,102,115,  0]

  integer, parameter :: BLKDAT_IFORST_IE(MXFRCDS_IE) = [integer :: &
       &3,  4,  5,  4,  7, 10,  4, 14, 16, 17,&
       &4,  9, 11, 12, 19, 20, 11,  9, 12,  4]


  !     OCURHT ZEROES OUT PROBABILITIES WHICH CANNOT OCCUR BY DEFINITION.
  !     DIMENSIONED AT (16,MAXSP) WHERE THE FIRST INDEX IS A HABITAT TYPE.
  !     FOR SPECIES EXPANSION, NONE OF THE ADDED SPECIES HAVE NATURAL REGEN.

  real, parameter :: BLKDAT_OCURHT_IE(16,MAXSP_IE) = reshape([real :: &
       &0.0,0.0,0.0,0.0,1.0,1.0,1.0,1.0,1.0,1.0,0.0,1.0,1.0,0.0,1.0,0.0,&
       &spread(1.0,1,13),0.0,1.0,0.0,&
       &spread(1.0,1,15), 0.0,&
       &0.0,0.0,0.0,0.0,1.0,1.0,1.0,1.0,1.0,1.0,1.0,1.0,1.0,1.0,1.0,0.0,&
       &spread(0.0,1,9),1.0,spread(0.0,1,6),&
       &0.0,0.0,0.0,0.0,0.0,0.0,0.0,0.0,1.0,1.0,0.0,0.0,0.0,0.0,0.0,0.0,&
       &spread(1.0,1,16),&
       &0.0,0.0,0.0,0.0,1.0,1.0,1.0,1.0,1.0,1.0,1.0,1.0,1.0,1.0,1.0,1.0,&
       &0.0,0.0,0.0,0.0,1.0,1.0,1.0,0.0,1.0,1.0,1.0,1.0,1.0,1.0,1.0,1.0,&
       &1.0,1.0,1.0,1.0,1.0,1.0,1.0,1.0,1.0,spread(0.0,1,7),&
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
       &spread(0.0,1,16)], [16,MAXSP_IE])


  !     OCURNF ZEROES OUT PROBABILITIES ON NATIONAL FORESTS BY SPECIES.

  real, parameter :: BLKDAT_OCURNF_IE(20,MAXSP_IE) = reshape([real :: &
       &0.,0.,0.,1.,1.,0.,1.,0.,0.,1.,spread(0.0,1,3),1.,0.,1.,0.,0.,0.,0.,&
       &0.,0.,spread(1.0,1,3),0.,1.,0.,1.,1.,spread(0.0,1,3),1.,0.,1.,1.,0.,1.,0.,&
       &0.,0.,spread(1.0,1,3),0.,1.,0.,spread(1.0,1,4),0.,1.,0.,1.,1.,0.,1.,1.,&
       &0.,0.,spread(1.0,1,3),0.,1.,0.,0.,1.,spread(0.0,1,3),1.,0.,1.,1.,0.,1.,1.,&
       &spread(0.0,1,3),1.,1.,0.,1.,spread(0.0,1,6),1.,0.,1.,spread(0.0,1,4),&
       &spread(0.0,1,3),1.,1.,0.,1.,spread(0.0,1,6),1.,0.,1.,1.,spread(0.0,1,3),&
       &0.,0.,spread(1.0,1,3),0.,1.,0.,spread(1.0,1,4),0.,1.,0.,1.,1.,0.,1.,1.,&
       &0.,0.,spread(1.0,1,3),0.,1.,0.,spread(1.0,1,4),0.,1.,0.,1.,1.,0.,1.,1.,&
       &0.,0.,spread(1.0,1,3),0.,1.,0.,spread(1.0,1,4),0.,1.,0.,1.,1.,0.,1.,1.,&
       &0.,0.,spread(1.0,1,3),0.,1.,0.,1.,spread(0.0,1,4),1.,0.,1.,1.,0.,1.,1.,&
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
       &spread(0.0,1,20)], [20,MAXSP_IE])

  integer, parameter :: BLKDAT_JTYPE_IE(122) = [integer :: &
       &10,100,110,130,140,160,170,180,190,200,&
       &210,220,230,250,260,280,290,310,320,330,&
       &340,350,360,370,380,400,410,420,430,440,&
       &450,460,470,480,500,501,502,505,506,510,&
       &515,516,520,529,530,540,545,550,555,560,&
       &565,570,575,579,590,600,610,620,630,635,&
       &640,650,660,670,675,680,685,690,700,701,&
       &710,720,730,740,750,770,780,790,800,810,&
       &820,830,840,850,860,870,890,900,910,920,&
       &925,930,940,950,999,spread(0,1,27)]

  character(len=4), parameter :: BLKDAT_NSP_IE(MAXSP_IE,3) = reshape([character(len=4) :: &
       &'WP1','WL1','DF1','GF1','WH1','RC1','LP1','ES1','AF1',&
       &'PP1','MH1','WB1','LM1','LL1','PM1','RM1','PY1','AS1',&
       &'CO1','MM1','PB1','OH1','OS1',&
       &'WP2','WL2','DF2','GF2','WH2','RC2','LP2','ES2','AF2',&
       &'PP2','MH2','WB2','LM2','LL2','PM2','RM2','PY2','AS2',&
       &'CO2','MM2','PB2','OH2','OS2',&
       &'WP3','WL3','DF3','GF3','WH3','RC3','LP3','ES3','AF3',&
       &'PP3','MH3','WB3','LM3','LL3','PM3','RM3','PY3','AS3',&
       &'CO3','MM3','PB3','OH3','OS3'], [MAXSP_IE,3])


  !   COMMON STATEMENT FOR COEFFS VARIABLES

  real, parameter :: BLKDAT_HT1_IE(MAXSP_IE) = [real :: &
       &5.19988, 4.97407, 4.81519, 5.00233, 4.97331, 4.89564,&
       &4.62171, 4.92190, 4.76537, 4.92880, 4.77951, 4.97407,&
       &4.19200, 4.76537,     3.2,     3.2, 4.19200, 4.44210,&
       &4.44210, 4.44210, 4.44210, 4.44210, 4.77951]

  real, parameter :: BLKDAT_HT2_IE(MAXSP_IE) = [real :: &
       &-9.26718,-6.78347,-7.29306,-8.19365,-8.19730,-8.39057,&
       &-5.32481,-8.30289,-7.61062,-9.32795,-9.31743,-6.78347,&
       &-5.16510,-7.61062,    -5.0,    -5.0,-5.16510,-6.54050,&
       &-6.54050,-6.54050,-6.54050,-6.54050,-9.31743]


  !  RESIDUAL ERROR ESTIMATES WERE MULTIPLIED BY 0.75 TO APPROXIMATE
  !  CORRECTION FOR MEASUREMENT ERROR; 5/10/91--WRW.

  real, parameter :: BLKDAT_SIGMAR_IE(MAXSP_IE) = [real :: &
       &0.3814,  0.4243,  0.4243,  0.4166,  0.4011,  0.4125,&
       &0.3606,  0.4121,  0.4345,  0.4243,  0.3433,  0.4243,&
       &0.4671,  0.4345,  0.2000,  0.2000,  0.4671,  0.3750,&
       &0.2000,  0.3750,  0.3750,  0.2000,  0.3433]

  ! KT: native initialization tables.
  integer, parameter :: BLKDAT_KOTHAB_KT(175) = [integer :: &
       &10,65,70,74,79,91,92,93,95,100,110,120,130,140,141,&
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

  real, parameter :: BLKDAT_COR2_KT(MAXSP) = [real :: &
       &spread(1.,1,(MAXSP))]

  real, parameter :: BLKDAT_HCOR2_KT(MAXSP) = [real :: &
       &spread(1.,1,(MAXSP))]

  real, parameter :: BLKDAT_RCOR2_KT(MAXSP) = [real :: &
       &spread(1.0,1,(MAXSP))]


  !  COMMON STATEMENT FOR ESCOMN VARIABLE

  real, parameter :: BLKDAT_XMIN_KT(MAXSP_KT) = [real :: &
       &1.0, 1.0, 1.0, 0.5, 0.5, 0.5, 1.0, 0.5, 0.5, 1.0, 0.5]

  real, parameter :: BLKDAT_DBHMID_KT(NDBHCL) = [real :: &
       &1.0,3.0,5.0,7.0,9.0,12.0,16.0,20.0,24.0,28.0]

  integer, parameter :: BLKDAT_ISPSPE_KT(NSPSPE_KT) = [integer :: &
       &spread(12,1,(NSPSPE_KT))]

  real, parameter :: BLKDAT_BNORML_KT(20) = [real :: &
       &spread(1.0,1,3),1.046,1.093,1.139,1.186,1.232,&
       &1.278,1.325,1.371,1.418,1.464,1.510,1.557,1.603,1.649,1.696,&
       &1.742,1.789]

  real, parameter :: BLKDAT_HHTMAX_KT(MAXSP_KT) = [real :: &
       &23.0,27.0,spread(21.0,1,2),22.0,20.0,24.0,&
       &spread(18.0,1,2),17.0,22.0]

  integer, parameter :: BLKDAT_IFORCD_KT(MXFRCDS_KT) = [integer :: &
       &103,104,105,106,621,110,113,114,116,117,&
       &118,109,111,112,412,402,108,102,115,  0]

  integer, parameter :: BLKDAT_IFORST_KT(MXFRCDS_KT) = [integer :: &
       &3,  4,  5,  4,  7, 10,  4, 14, 16, 17,&
       &4,  9, 11, 12, 19, 20, 11,  9, 12,  4]


  !     OCURHT ZEROES OUT PROBABILITIES WHICH CANNOT OCCUR BY DEFINITION.

  real, parameter :: BLKDAT_OCURHT_KT(16,11) = reshape([real :: &
       &0.0,0.0,0.0,0.0,1.0,1.0,1.0,1.0,1.0,1.0,0.0,1.0,1.0,0.0,1.0,0.0,&
       &spread(1.0,1,13),                                             0.0,1.0,0.0,&
       &spread(1.0,1,15), 0.0,&
       &0.0,0.0,0.0,0.0,1.0,1.0,1.0,1.0,1.0,1.0,1.0,1.0,1.0,1.0,1.0,0.0,&
       &spread(0.0,1,9),1.0,spread(0.0,1,6),&
       &0.0,0.0,0.0,0.0,0.0,0.0,0.0,0.0,1.0,1.0,0.0,0.0,0.0,0.0,0.0,0.0,&
       &spread(1.0,1,16),&
       &0.0,0.0,0.0,0.0,1.0,1.0,1.0,1.0,1.0,1.0,1.0,1.0,1.0,1.0,1.0,1.0,&
       &0.0,0.0,0.0,0.0,1.0,1.0,1.0,0.0,1.0,1.0,1.0,1.0,1.0,1.0,1.0,1.0,&
       &1.0,1.0,1.0,1.0,1.0,1.0,1.0,1.0,1.0,spread(0.0,1,7),            spread(0.0,1,16)], [16,11])


  !     OCURNF ZEROES OUT PROBABILITIES ON NATIONAL FORESTS BY SPECIES.

  real, parameter :: BLKDAT_OCURNF_KT(20,11) = reshape([real :: &
       &0.,0.,0.,1.,1.,0.,1.,0.,0.,1.,spread(0.0,1,3),   1.,0.,1.,0.,0.,0.,0.,&
       &0.,0.,spread(1.0,1,3),   0.,1.,0.,1.,1.,spread(0.0,1,3),   1.,0.,1.,1.,0.,1.,0.,&
       &0.,0.,spread(1.0,1,3),   0.,1.,0.,spread(1.0,1,4),      0.,1.,0.,1.,1.,0.,1.,1.,&
       &0.,0.,spread(1.0,1,3),   0.,1.,0.,0.,1.,spread(0.0,1,3),   1.,0.,1.,1.,0.,1.,1.,&
       &spread(0.0,1,3),   1.,1.,0.,1.,spread(0.0,1,6),            1.,0.,1.,spread(0.0,1,4),&
       &spread(0.0,1,3),   1.,1.,0.,1.,spread(0.0,1,6),            1.,0.,1.,1.,spread(0.0,1,3),&
       &0.,0.,spread(1.0,1,3),   0.,1.,0.,spread(1.0,1,4),      0.,1.,0.,1.,1.,0.,1.,1.,&
       &0.,0.,spread(1.0,1,3),   0.,1.,0.,spread(1.0,1,4),      0.,1.,0.,1.,1.,0.,1.,1.,&
       &0.,0.,spread(1.0,1,3),   0.,1.,0.,spread(1.0,1,4),      0.,1.,0.,1.,1.,0.,1.,1.,&
       &0.,0.,spread(1.0,1,3),0.,1.,0.,1.,spread(0.0,1,4),1.,0.,1.,1.,0.,1.,1.,  spread(0.0,1,20)], [20,11])

  integer, parameter :: BLKDAT_JTYPE_KT(122) = [integer :: &
       &10,100,110,130,140,160,170,180,190,200,&
       &210,220,230,250,260,280,290,310,320,330,&
       &340,350,360,370,380,400,410,420,430,440,&
       &450,460,470,480,500,501,502,505,506,510,&
       &515,516,520,529,530,540,545,550,555,560,&
       &565,570,575,579,590,600,610,620,630,635,&
       &640,650,660,670,675,680,685,690,700,701,&
       &710,720,730,740,750,770,780,790,800,810,&
       &820,830,840,850,860,870,890,900,910,920,&
       &925,930,940,950,999,spread(0,1,27)]

  character(len=4), parameter :: BLKDAT_NSP_KT(MAXSP_KT,3) = reshape([character(len=4) :: &
       &'WP1','WL1','DF1','GF1','WH1','RC1','LP1','ES1','AF1',&
       &'PP1','OT1','WP2','WL2','DF2','GF2','WH2','RC2','LP2','ES2',&
       &'AF2','PP2','OT2',&
       &'WP3','WL3','DF3','GF3','WH3','RC3','LP3','ES3','AF3','PP3','OT3'&
       &], [MAXSP_KT,3])


  !   COMMON STATEMENT FOR COEFFS VARIABLES

  real, parameter :: BLKDAT_HT1_KT(MAXSP_KT) = [real :: &
       &5.186772,5.054504,4.876799,5.063864,4.927262,4.881348,&
       &4.777827,5.079578,4.930150,5.019903,4.77951]

  real, parameter :: BLKDAT_HT2_KT(MAXSP_KT) = [real :: &
       &-10.421897,-8.618720,-9.146701,-9.892393,-8.727470,-9.628555,&
       &-6.336417,-10.201550,-8.825197,-12.014787,-9.31743]


  !  RESIDUAL ERROR ESTIMATES WERE MULTIPLIED BY 0.75 TO APPROXIMATE
  !  CORRECTION FOR MEASUREMENT ERROR; 5/10/91--WRW.

  real, parameter :: BLKDAT_SIGMAR_KT(MAXSP_KT) = [real :: &
       &0.4099,  0.4263,  0.4149,  0.4069,  0.3989,  0.4003,&
       &0.3861,  0.4171,  0.4249,  0.3891,  0.3433]

  ! LS: native initialization tables.

  !  SPECIES SPECIFIC BARK RATIOS.  FROM RAILE, G.K. 1982. ESTIMATING
  !  STUMP VOLUME. RES. PAP. NC-224, 4 P.

  real, parameter :: BLKDAT_BKRAT_LS(MAXSP_LS) = [real :: &
       &spread(.91,1,5),spread(.95,1,2),spread(.94,1,3),.95,spread(.91,1,3),spread(.94,1,2),.93,&
       &spread(.94,1,3),spread(.93,1,3),&
       &.94,.92,spread(.94,1,3),.92,spread(.91,1,4),spread(.92,1,3),spread(.94,1,3),spread(.92,1,3),spread(.94,1,6),&
       &spread(.92,1,20)]

  real, parameter :: BLKDAT_COR2_LS(MAXSP) = [real :: &
       &spread(1.,1,(MAXSP))]

  real, parameter :: BLKDAT_HCOR2_LS(MAXSP) = [real :: &
       &spread(1.,1,(MAXSP))]

  real, parameter :: BLKDAT_RCOR2_LS(MAXSP) = [real :: &
       &spread(1.0,1,(MAXSP))]


  !   COMMON STATEMENT FOR ESCOMN VARIABLE

  !   HHTMAX, IFORST, OCURHT, AND OCURNF HAVE ALL BEEN SET TO ONE
  !   VALUE FOR THE LS VARIANT.

  real, parameter :: BLKDAT_XMIN_LS(MAXSP_LS) = [real :: &
       &0.33, 0.33, 0.25, 0.25, 0.33, 0.25, 0.25, 0.33, 0.25, 0.50,&
       &0.33, 0.25, 0.25, 0.33, 0.33, 0.42, 0.42, 0.42, 1.00, 0.42,&
       &0.33, 0.33, 0.50, 0.42, 0.33, 0.25, 0.25, 0.25, 0.42, 0.33,&
       &0.33, 0.25, 0.33, 0.42, 0.33, 1.40, 0.50, 0.33, 0.33, 0.42,&
       &0.42, 0.42, 0.42, 0.50, 0.33, 0.33, 0.42, 0.58, 0.33, 0.33,&
       &0.25, 2.10, 0.42, 0.50, 0.25, 0.25, 0.25, 0.42, 0.33, 0.58,&
       &0.33, 2.10, 0.33, 4.70, 1.00, 2.10, 0.50, 2.10]

  real, parameter :: BLKDAT_HHTMAX_LS(MAXSP_LS) = [real :: &
       &14., 20., 18., 18., 20., 18., 18., 20., 16., 24.,&
       &16., 16., 16., 16., 18., 24., 24., 18., 20., 26.,&
       &16., 12., 20., 22., 16., 16., 16., 14., 24., 16.,&
       &16., 14., 12., 20., 16., 20., 20., 14., 14., 20.,&
       &20., 24., 18., 20., 18., 20., 20., 24., 10., 16.,&
       &18., 20., 20., 20., 12., 18., 16., 20., 16., 24.,&
       &30., 20., 20., 20., 32., 20., 18., 20.]

  real, parameter :: BLKDAT_DBHMID_LS(NDBHCL) = [real :: &
       &1.0,3.0,5.0,7.0,9.0,12.0,16.0,20.0,24.0,28.0]

  real, parameter :: BLKDAT_BNORML_LS(20) = [real :: &
       &spread(1.0,1,3),1.046,1.093,1.139,1.186,1.232,&
       &1.278,1.325,1.371,1.418,1.464,1.510,1.557,1.603,1.649,1.696,&
       &1.742,1.789]

  integer, parameter :: BLKDAT_IFORST_LS(MXFRCDS_LS) = [integer :: &
       &spread(1,1,(MXFRCDS_LS))]

  integer, parameter :: BLKDAT_IFORCD_LS(MXFRCDS_LS) = [integer :: &
       &902,903,904,906,907,909,910,913,spread(0,1,12)]

  integer, parameter :: BLKDAT_ISPSPE_LS(NSPSPE_LS) = [integer :: &
       &15,16,17,18,19,20,21,22,23,24,25,26,27,28,29,30,31,32,&
       &33,34,35,36,37,38,39,40,41,42,43,45,46,47,48,50,51,52,&
       &53,54,55,56,57,58,59,60,61,62,63,64,65,66,67,68]


  !     OCURHT ZEROES OUT PROBABILITIES WHICH CANNOT OCCUR BY DEFINITION.

  real, parameter :: BLKDAT_OCURHT_LS(16,68) = reshape([real :: &
       &spread(1.0,1,(16)*(68))], [16,68])


  !     OCURNF ZEROES OUT PROBABILITIES ON NATIONAL FORESTS BY SPECIES.

  real, parameter :: BLKDAT_OCURNF_LS(20,68) = reshape([real :: &
       &spread(1.0,1,(20)*(68))], [20,68])

  integer, parameter :: BLKDAT_JTYPE_LS(122) = [integer :: &
       &spread(0,1,(122))]

  character(len=4), parameter :: BLKDAT_NSP_LS(MAXSP_LS,3) = reshape([character(len=4) :: &
       &'JP1','SC1','RN1','RP1','WP1','WS1','NS1','BF1','BS1',&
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
       &'BG3','SY3','PR3','CC3','PL3','WI3','BL3','DM3','SS3','MA3'], [MAXSP_LS,3])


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

  real, parameter :: BLKDAT_SIGMAR_LS(MAXSP_LS) = [real :: &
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

  real, parameter :: BLKDAT_HT1_LS(MAXSP_LS) = [real :: &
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

  real, parameter :: BLKDAT_HT2_LS(MAXSP_LS) = [real :: &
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

  ! NC: native initialization tables.

  !     TYPE DECLARATIONS AND COMMON STATEMENT FOR CONTROL VARIABLES.

  real, parameter :: BLKDAT_COR2_NC(MAXSP) = [real :: &
       &spread(1.,1,(MAXSP))]

  real, parameter :: BLKDAT_HCOR2_NC(MAXSP) = [real :: &
       &spread(1.,1,(MAXSP))]

  real, parameter :: BLKDAT_RCOR2_NC(MAXSP) = [real :: &
       &spread(1.0,1,(MAXSP))]

  real, parameter :: BLKDAT_BKRAT_NC(MAXSP) = [real :: &
       &spread(0.,1,(MAXSP))]


  !     DATA STATEMENT FOR ESCOMN

  real, parameter :: BLKDAT_XMIN_NC(MAXSP_NC) = [real :: &
       &1., 1., 1., .5, 1., .5, .5, 1., .5, 1., 1., 1.]

  real, parameter :: BLKDAT_DBHMID_NC(NDBHCL) = [real :: &
       &1.0,3.0,5.0,7.0,9.0,12.0,16.0,20.0,24.0,28.0]

  integer, parameter :: BLKDAT_ISPSPE_NC(NSPSPE_NC) = [integer :: &
       &5,7,8,12]

  real, parameter :: BLKDAT_BNORML_NC(20) = [real :: &
       &spread(1.0,1,3),1.046,1.093,1.139,1.186,1.232,&
       &1.278,1.325,1.371,1.418,1.464,1.510,1.557,1.603,1.649,1.696,&
       &1.742,1.789]

  real, parameter :: BLKDAT_HHTMAX_NC(MAXSP_NC) = [real :: &
       &27., 31., 25., 25., 26., 24., 28., 20.,&
       &20., 18., 26., 25.]

  integer, parameter :: BLKDAT_IFORCD_NC(MXFRCDS_NC) = [integer :: &
       &103,104,105,106,621,110,113,114,116,117,&
       &118,109,111,112,412,402,108,102,115,  0]

  integer, parameter :: BLKDAT_IFORST_NC(MXFRCDS_NC) = [integer :: &
       &3,  4,  5,  4,  7, 10,  4, 14, 16, 17,&
       &4,  9, 11, 12, 19, 20, 11,  9, 12,  4]


  !     OCURHT ZEROES OUT PROBABILITIES WHICH CANNOT OCCUR BY DEFINITION.
  real, parameter :: BLKDAT_OCURHT_NC(16,12) = reshape([real :: &
       &0.0,0.0,0.0,0.0,1.0,1.0,1.0,1.0,1.0,1.0,0.0,1.0,1.0,0.0,1.0,0.0,&
       &spread(1.0,1,13),                                             0.0,1.0,0.0,&
       &spread(1.0,1,15), 0.0,&
       &0.0,0.0,0.0,0.0,1.0,1.0,1.0,1.0,1.0,1.0,1.0,1.0,1.0,1.0,1.0,0.0,&
       &spread(0.0,1,9),1.0,spread(0.0,1,6),&
       &0.0,0.0,0.0,0.0,0.0,0.0,0.0,0.0,1.0,1.0,0.0,0.0,0.0,0.0,0.0,0.0,&
       &spread(1.0,1,16),&
       &0.0,0.0,0.0,0.0,1.0,1.0,1.0,1.0,1.0,1.0,1.0,1.0,1.0,1.0,1.0,1.0,&
       &0.0,0.0,0.0,0.0,1.0,1.0,1.0,0.0,1.0,1.0,1.0,1.0,1.0,1.0,1.0,1.0,&
       &1.0,1.0,1.0,1.0,1.0,1.0,1.0,1.0,1.0,spread(0.0,1,7),&
       &spread(0.0,1,16),&
       &spread(0.0,1,16)], [16,12])


  !     OCURNF ZEROES OUT PROBABILITIES ON NATIONAL FORESTS BY SPECIES.
  real, parameter :: BLKDAT_OCURNF_NC(20,12) = reshape([real :: &
       &0.,0.,0.,1.,1.,0.,1.,0.,0.,1.,spread(0.0,1,3),   1.,0.,1.,0.,0.,0.,0.,&
       &0.,0.,spread(1.0,1,3),   0.,1.,0.,1.,1.,spread(0.0,1,3),   1.,0.,1.,1.,0.,1.,0.,&
       &0.,0.,spread(1.0,1,3),   0.,1.,0.,spread(1.0,1,4),      0.,1.,0.,1.,1.,0.,1.,1.,&
       &0.,0.,spread(1.0,1,3),   0.,1.,0.,0.,1.,spread(0.0,1,3),   1.,0.,1.,1.,0.,1.,1.,&
       &spread(0.0,1,3),   1.,1.,0.,1.,spread(0.0,1,6),            1.,0.,1.,spread(0.0,1,4),&
       &spread(0.0,1,3),   1.,1.,0.,1.,spread(0.0,1,6),            1.,0.,1.,1.,spread(0.0,1,3),&
       &0.,0.,spread(1.0,1,3),   0.,1.,0.,spread(1.0,1,4),      0.,1.,0.,1.,1.,0.,1.,1.,&
       &0.,0.,spread(1.0,1,3),   0.,1.,0.,spread(1.0,1,4),      0.,1.,0.,1.,1.,0.,1.,1.,&
       &0.,0.,spread(1.0,1,3),   0.,1.,0.,spread(1.0,1,4),      0.,1.,0.,1.,1.,0.,1.,1.,&
       &0.,0.,spread(1.0,1,3),0.,1.,0.,1.,spread(0.0,1,4),1.,0.,1.,1.,0.,1.,1.,&
       &spread(0.0,1,20),&
       &spread(0.0,1,20)], [20,12])

  integer, parameter :: BLKDAT_JTYPE_NC(122) = [integer :: &
       &130,170,250,260,280,290,310,320,330,420,&
       &470,510,520,530,540,550,570,610,620,640,&
       &660,670,680,690,710,720,730,830,850,999,spread(0,1,92)]

  character(len=4), parameter :: BLKDAT_NSP_NC(MAXSP_NC,3) = reshape([character(len=4) :: &
       &'OS1','SP1','DF1','WF1','MA1','IC1','BO1','TO1','RF1',&
       &'PP1','OH1','RW1',&
       &'OS2','SP2','DF2','WF2','MA2','IC2','BO2','TO2','RF2',&
       &'PP2','OH2','RW2',&
       &'OS3','SP3','DF3','WF3','MA3','IC3','BO3','TO3','RF3',&
       &'PP3','OH3','RW3'], [MAXSP_NC,3])


  !   COMMON STATEMENT FOR COEFFS VARIABLES

  real, parameter :: BLKDAT_HT1_NC(MAXSP_NC) = [real :: &
       &4.78737,4.74961,4.78737,&
       &4.80268,4.73881,4.89619,&
       &4.80420,4.66181,4.83642,&
       &4.23251,4.66181,5.3401]

  real, parameter :: BLKDAT_HT2_NC(MAXSP_NC) = [real :: &
       &-7.31698,-7.19103,-7.31698,-8.40657,-9.44913,&
       &-12.55873,-9.92422,-8.33117,-7.04795,-8.31711,&
       &-8.33117,-15.9354]


  !  RESIDUAL ERROR ESTIMATES MULTIPLIED BY 0.75 TO APPROXIMATE
  !  CORRECTION FOR MEASUREMENT ERROR:  6/11/91 WRW.

  real, parameter :: BLKDAT_SIGMAR_NC(MAXSP_NC) = [real :: &
!    & 0.4400 , 0.3617 , 0.4400 , 0.4400 , 0.4408 , 0.4684,
       !    & 0.4721 , 0.4744 , 0.4182 , 0.2606 , 0.4744 /
       &0.3300,  0.2713,  0.3300,  0.3300,  0.3306,  0.3513,&
       &0.3541,  0.3558,  0.3136,  0.1954,  0.3558,  0.6178]

  ! NE: native initialization tables.

  !  SPECIES SPECIFIC BARK RATIOS

  real, parameter :: BLKDAT_BKRAT_NE(MAXSP_NE) = [real :: &
       &.9349,.9349,.956,spread(.9324,1,4),.920,.920,.890,.964,&
       &spread(.950,1,4),spread(.934,1,2),spread(.964,1,8),.950,spread(.920,1,3),spread(.948,1,3),spread(.948,1,2),&
       &spread(.900,1,5),.950,spread(.900,1,5),spread(.900,1,3),spread(.900,1,5),.940,spread(.910,1,5),spread(.900,1,4),&
       &spread(.880,1,3),spread(.900,1,2),spread(.900,1,2),spread(.900,1,27),spread(.900,1,11)]

  real, parameter :: BLKDAT_COR2_NE(MAXSP) = [real :: &
       &spread(1.,1,(MAXSP))]

  real, parameter :: BLKDAT_HCOR2_NE(MAXSP) = [real :: &
       &spread(1.,1,(MAXSP))]

  real, parameter :: BLKDAT_RCOR2_NE(MAXSP) = [real :: &
       &spread(1.0,1,(MAXSP))]


  !   COMMON STATEMENT FOR ESCOMN VARIABLE

  !   HHTMAX, IFORST, OCURHT, AND OCURNF HAVE ALL BEEN SET TO ONE
  !   VALUE FOR THE NE VARIANT.

  real, parameter :: BLKDAT_XMIN_NE(MAXSP_NE) = [real :: &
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

  real, parameter :: BLKDAT_HHTMAX_NE(MAXSP_NE) = [real :: &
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

  real, parameter :: BLKDAT_DBHMID_NE(NDBHCL) = [real :: &
       &1.0,3.0,5.0,7.0,9.0,12.0,16.0,20.0,24.0,28.0]

  real, parameter :: BLKDAT_BNORML_NE(20) = [real :: &
       &spread(1.0,1,3),1.046,1.093,1.139,1.186,1.232,&
       &1.278,1.325,1.371,1.418,1.464,1.510,1.557,1.603,1.649,1.696,&
       &1.742,1.789]

  integer, parameter :: BLKDAT_IFORST_NE(MXFRCDS_NE) = [integer :: &
       &spread(1,1,(MXFRCDS_NE))]

  integer, parameter :: BLKDAT_IFORCD_NE(MXFRCDS_NE) = [integer :: &
       &911,919,920,921,922,spread(0,1,15)]

  integer, parameter :: BLKDAT_ISPSPE_NE(NSPSPE_NE) = [integer :: &
       &20,26,27,28,29,30,31,32,33,34,35,36,37,38,39,40,41,42,&
       &43,44,45,46,47,48,49,50,51,52,53,54,55,56,57,58,59,60,&
       &61,62,63,64,65,66,67,68,69,70,72,73,74,75,76,77,78,79,&
       &80,81,82,83,84,85,86,87,88,89,90,91,92,93,94,95,96,97,&
       &99,100,101,102,103,104,105,106,107,108]


  !     OCURHT ZEROES OUT PROBABILITIES WHICH CANNOT OCCUR BY DEFINITION.

  real, parameter :: BLKDAT_OCURHT_NE(16,MAXSP_NE) = reshape([real :: &
       &spread(1.0,1,(16)*(MAXSP_NE))], [16,MAXSP_NE])


  !     OCURNF ZEROES OUT PROBABILITIES ON NATIONAL FORESTS BY SPECIES.

  real, parameter :: BLKDAT_OCURNF_NE(20,MAXSP_NE) = reshape([real :: &
       &spread(1.0,1,(20)*(MAXSP_NE))], [20,MAXSP_NE])

  integer, parameter :: BLKDAT_JTYPE_NE(122) = [integer :: &
       &130,170,250,260,280,290,310,320,330,420,&
       &470,510,520,530,540,550,570,610,620,640,&
       &660,670,680,690,710,720,730,830,850,999,spread(0,1,92)]

  character(len=4), parameter :: BLKDAT_NSP_NE(MAXSP_NE,3) = reshape([character(len=4) :: &
       &'BF1','TA1','WS1','RS1','NS1','BS1','PI1','RN1','WP1',&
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
       &'PR3'], [MAXSP_NE,3])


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

  real, parameter :: BLKDAT_SIGMAR_NE(MAXSP_NE) = [real :: &
       &.016,.025,.025,spread(.022,1,4),.058,.071,.053,.036,spread(.019,1,4),&
       &spread(.025,1,2),spread(.036,1,8),.112,spread(.093,1,3),spread(.102,1,3),spread(.074,1,2),spread(.029,1,5),.054,&
       &spread(.063,1,5),&
       &spread(.189,1,3),spread(.070,1,5),.075,spread(.066,1,5),spread(.091,1,4),spread(.069,1,3),spread(.153,1,2),&
       &spread(.108,1,2),&
       &spread(.040,1,27),spread(.027,1,11)]

  ! OC: native initialization tables.

  !     TYPE DECLARATIONS AND COMMON STATEMENT FOR CONTROL VARIABLES.

  real, parameter :: BLKDAT_COR2_OC(MAXSP) = [real :: &
       &spread(1.,1,(MAXSP))]

  real, parameter :: BLKDAT_HCOR2_OC(MAXSP) = [real :: &
       &spread(1.,1,(MAXSP))]

  real, parameter :: BLKDAT_RCOR2_OC(MAXSP) = [real :: &
       &spread(1.0,1,(MAXSP))]

  real, parameter :: BLKDAT_BKRAT_OC(MAXSP) = [real :: &
       &spread(1.0,1,(MAXSP))]


  !   COMMON STATEMENT FOR ESCOMN VARIABLE

  real, parameter :: BLKDAT_XMIN_OC(MAXSP_OC) = [real :: &
       &0.5, 0.5, 0.3, 0.8, 0.8, 0.8, 0.8, 0.3, 0.5, 1.2,&
       &1.0, 1.0, 1.0, 1.0, 1.0, 0.8, 0.8, 1.0, 0.8, 1.2,&
       &1.0, 0.5, 1.0, 0.3, 0.8, 1.0, 0.5, 1.0, 1.0, 0.8,&
       &1.0, 0.8, 1.0, 0.5, 0.8, 0.8, 0.5, 0.8, 0.5, 0.8,&
       &1.0, 0.5, 1.0, 1.2, 1.2, 1.0, 0.3, 0.5, 0.75,1.0]

  integer, parameter :: BLKDAT_ISPSPE_OC(NSPSPE_OC) = [integer :: &
       &24,26,27,28,29,30,31,32,33,34,35,36,37,38,39,40,&
       &41,42,43,44,45,46,47,48,50]

  real, parameter :: BLKDAT_HHTMAX_OC(MAXSP) = [real :: &
       &spread(20.0,1,(MAXSP))]

  real, parameter :: BLKDAT_DBHMID_OC(NDBHCL) = [real :: &
       &1.0,3.0,5.0,7.0,9.0,12.0,16.0,20.0,24.0,28.0]

  real, parameter :: BLKDAT_BNORML_OC(20) = [real :: &
       &spread(1.0,1,3),1.046,1.093,1.139,1.186,1.232,1.278,1.325,1.371,&
       &1.418,1.464,1.510,1.557,1.603,1.649,1.696,1.742,1.789]

  integer, parameter :: BLKDAT_IFORCD_OC(MXFRCDS_OC) = [integer :: &
       &0,  0,  0,  0,  0,  0,  0,  0,  0,  0,&
       &0,  0,  0,  0,  0,  0,  0,  0,  0,  0]

  integer, parameter :: BLKDAT_IFORST_OC(MXFRCDS_OC) = [integer :: &
       &0,  0,  0,  0,  0,  0,  0,  0,  0,  0,&
       &0,  0,  0,  0,  0,  0,  0,  0,  0,  0]


  !     OCURHT ZEROES OUT PROBABILITIES WHICH CANNOT OCCUR BY DEFINITION.

  real, parameter :: BLKDAT_OCURHT_OC(16,MAXSP_OC) = reshape([real :: &
       &spread(0.0,1,(16)*(MAXSP_OC))], [16,MAXSP_OC])


  !     OCURNF ZEROES OUT PROBABILITIES ON NATIONAL FORESTS BY SPECIES.

  real, parameter :: BLKDAT_OCURNF_OC(20,MAXSP_OC) = reshape([real :: &
       &spread(0.0,1,(20)*(MAXSP_OC))], [20,MAXSP_OC])

  integer, parameter :: BLKDAT_JTYPE_OC(122) = [integer :: &
       &130,170,250,260,280,290,310,320,330,420,&
       &470,510,520,530,540,550,570,610,620,640,&
       &660,670,680,690,710,720,730,830,850,999,spread(0,1,92)]

  character(len=4), parameter :: BLKDAT_NSP_OC(MAXSP_OC,3) = reshape([character(len=4) :: &
       &'PC1','IC1','RC1','GF1','RF1','SH1','DF1','WH1','MH1','WB1',&
       &'KP1','LP1','CP1','LM1','JP1','SP1','WP1','PP1','MP1','GP1',&
       &'WJ1','BR1','GS1','PY1','OS1','LO1','CY1','BL1','EO1','WO1',&
       &'BO1','VO1','IO1','BM1','BU1','RA1','MA1','GC1','DG1','FL1',&
       &'WN1','TO1','SY1','AS1','CW1','WI1','CN1','CL1','OH1','RW1',&
       &'PC2','IC2','RC2','GF2','RF2','SH2','DF2','WH2','MH2','WB2',&
       &'KP2','LP2','CP2','LM2','JP2','SP2','WP2','PP2','MP2','GP2',&
       &'WJ2','BR2','GS2','PY2','OS2','LO2','CY2','BL2','EO2','WO2',&
       &'BO2','VO2','IO2','BM2','BU2','RA2','MA2','GC2','DG2','FL2',&
       &'WN2','TO2','SY2','AS2','CW2','WI2','CN2','CL2','OH2','RW2',&
       &'PC3','IC3','RC3','GF3','RF3','SH3','DF3','WH3','MH3','WB3',&
       &'KP3','LP3','CP3','LM3','JP3','SP3','WP3','PP3','MP3','GP3',&
       &'WJ3','BR3','GS3','PY3','OS3','LO3','CY3','BL3','EO3','WO3',&
       &'BO3','VO3','IO3','BM3','BU3','RA3','MA3','GC3','DG3','FL3',&
       &'WN3','TO3','SY3','AS3','CW3','WI3','CN3','CL3','OH3','RW3'], [MAXSP_OC,3])


  !   COMMON STATEMENT FOR COEFFS VARIABLES

  !   HT1 AND HT2 ARE HEIGHT DUBBING COEFFICIENTS FOR TREES 5.0" DBH
  !   AND LARGER.

  real, parameter :: BLKDAT_HT1_OC(MAXSP_OC) = [real :: &
       &4.7874,   5.2052,   4.7874,   5.2180,   5.2973,   5.2973,&
       &5.3076,   4.7874,   4.7874,   4.7874,   4.6843,   4.8358,&
       &4.7874,   4.7874,   5.1419,   5.3371,   5.2649,   5.3820,&
       &4.7874,   4.6236,   4.7874,   4.7874,   5.3401,   4.7874,&
       &4.7874,   4.6618,   4.6618,   4.6618,   4.6618,   3.8314,&
       &4.4907,   4.6618,   4.6618,   4.6618,   4.6618,   4.6618,&
       &4.4809,   4.6618,   4.6618,   4.6618,   4.6618,   4.6618,&
       &4.6618,   4.6618,   4.6618,   4.6618,   4.6618,   4.6618,&
       &4.6618,   5.3401]

  real, parameter :: BLKDAT_HT2_OC(MAXSP_OC) = [real :: &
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

  real, parameter :: BLKDAT_SIGMAR_OC(MAXSP_OC) = [real :: &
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

  real, parameter :: BLKDAT_HTT1_OC(MAXSP_OC,9) = reshape([real :: &
       &spread(0.,1,(MAXSP_OC)*(9))], [MAXSP_OC,9])

  ! OP: native initialization tables.

  ! TYPE DECLARATIONS AND COMMON STATEMENT FOR CONTROL VARIABLES.

  real, parameter :: BLKDAT_COR2_OP(MAXSP) = [real :: &
       &spread(1.,1,(MAXSP))]

  real, parameter :: BLKDAT_HCOR2_OP(MAXSP) = [real :: &
       &spread(1.,1,(MAXSP))]

  real, parameter :: BLKDAT_RCOR2_OP(MAXSP) = [real :: &
       &spread(1.0,1,(MAXSP))]

  real, parameter :: BLKDAT_BKRAT_OP(MAXSP) = [real :: &
       &spread(0.,1,(MAXSP))]


  ! COMMON STATEMENT FOR ESCOMN VARIABLE

  real, parameter :: BLKDAT_XMIN_OP(MAXSP_OP) = [real :: &
       &1.0, spread(1.5,1,2), spread(1.0,1,7), 1.4, spread(1.0,1,3), 1.3, 1.5,&
       &spread(1.0,1,13), 1.5, spread(1.0,1,9)]

  integer, parameter :: BLKDAT_ISPSPE_OP(NSPSPE_OP) = [integer :: &
       &17,21,22,23,24,25,26,27,28,33,34,35,36,37]

  real, parameter :: BLKDAT_HHTMAX_OP(MAXSP_OP) = [real :: &
       &spread(20.0,1,21),50.0,spread(20.0,1,17)]

  real, parameter :: BLKDAT_DBHMID_OP(NDBHCL) = [real :: &
       &1.0,3.0,5.0,7.0,9.0,12.0,16.0,20.0,24.0,28.0]

  real, parameter :: BLKDAT_BNORML_OP(20) = [real :: &
       &spread(1.0,1,3),1.046,1.093,1.139,1.186,1.232,1.278,1.325,1.371,&
       &1.418,1.464,1.510,1.557,1.603,1.649,1.696,1.742,1.789]

  integer, parameter :: BLKDAT_IFORCD_OP(MXFRCDS_OP) = [integer :: &
       &0,  0,  0,  0,  0,  0,  0,  0,  0,  0,&
       &0,  0,  0,  0,  0,  0,  0,  0,  0,  0]

  integer, parameter :: BLKDAT_IFORST_OP(MXFRCDS_OP) = [integer :: &
       &0,  0,  0,  0,  0,  0,  0,  0,  0,  0,&
       &0,  0,  0,  0,  0,  0,  0,  0,  0,  0]


  !     OCURHT ZEROES OUT PROBABILITIES WHICH CANNOT OCCUR BY DEFINITION.

  real, parameter :: BLKDAT_OCURHT_OP(16,MAXSP_OP) = reshape([real :: &
       &spread(0.0,1,(16)*(MAXSP_OP))], [16,MAXSP_OP])


  !     OCURNF ZEROES OUT PROBABILITIES ON NATIONAL FORESTS BY SPECIES.

  real, parameter :: BLKDAT_OCURNF_OP(20,MAXSP_OP) = reshape([real :: &
       &spread(0.0,1,(20)*(MAXSP_OP))], [20,MAXSP_OP])

  integer, parameter :: BLKDAT_JTYPE_OP(122) = [integer :: &
       &130,170,250,260,280,290,310,320,330,420,&
       &470,510,520,530,540,550,570,610,620,640,&
       &660,670,680,690,710,720,730,830,850,999,spread(0,1,92)]

  character(len=4), parameter :: BLKDAT_NSP_OP(MAXSP_OP,3) = reshape([character(len=4) :: &
       &'SF1','WF1','GF1','AF1','RF1','SS1','NF1','YC1',&
       &'IC1','ES1','LP1','JP1','SP1','WP1','PP1','DF1','RW1','RC1',&
       &'WH1','MH1','BM1','RA1','MA1','TO1','GC1','AS1','CW1','WO1','WJ1',&
       &'LL1','WB1','KP1','PY1','DG1','HT1','CH1','WI1','__1','OT1',&
       &'SF2','WF2','GF2','AF2','RF2','SS2','NF2','YC2',&
       &'IC2','ES2','LP2','JP2','SP2','WP2','PP2','DF2','RW2','RC2',&
       &'WH2','MH2','BM2','RA2','MA2','TO2','GC2','AS2','CW2','WO2','WJ2',&
       &'LL2','WB2','KP2','PY2','DG2','HT2','CH2','WI2','__2','OT2',&
       &'SF3','WF3','GF3','AF3','RF3','SS3','NF3','YC3',&
       &'IC3','ES3','LP3','JP3','SP3','WP3','PP3','DF3','RW3','RC3',&
       &'WH3','MH3','BM3','RA3','MA3','TO3','GC3','AS3','CW3','WO3','WJ3',&
       &'LL3','WB3','KP3','PY3','DG3','HT3','CH3','WI3','__3','OT3'], [MAXSP_OP,3])


  ! COMMON STATEMENT FOR COEFFS VARIABLES

  !   HT1 AND HT2 ARE HEIGHT DUBBING COEFFICIENTS FOR TREES 5.0" DBH
  !   AND LARGER.

  real, parameter :: BLKDAT_HT1_OP(MAXSP_OP) = [real :: &
       &5.487, spread(5.308,1,2), spread(5.313,1,2), 5.517, 5.327, 5.143, spread(5.188,1,2), 4.865,&
       &5.333, spread(5.382,1,2), 5.333, 5.563, 5.3401, 5.233, 5.355, 5.081,&
       &4.700, 4.875, spread(5.152,1,7), spread(5.188,1,4), spread(5.152,1,6)]

  real, parameter :: BLKDAT_HT2_OP(MAXSP_OP) = [real :: &
       &-16.701, spread(-13.624,1,2), spread(-15.321,1,2), -17.944, -15.450, -13.497,&
       &spread(-13.801,1,2), -9.305, -17.762, spread(-15.866,1,2), -17.762, -16.475,&
       &-15.9354, -14.737, -13.878, -13.430, -6.326, -8.639,&
       &spread(-13.576,1,7), spread(-13.801,1,4), spread(-13.576,1,6)]


  !  SIGMAR VALUES FOR SF,SS,DF,RC,WH,RA MULTIPLIED BY .75
  !  TO CORRECT FOR BIAS IN THE FITTING PROCEDURE.
  !  **REFIT CHANGES SPCS SS,DF,RC,WH (1,6,16,18,19) DMD 060396
  !  **REFIT OF WO(28) by GOULD&HARRINGTON ESM 041910

  real, parameter :: BLKDAT_SIGMAR_OP(MAXSP_OP) = [real :: &
       &0.3428, spread(0.4390,1,2), 0.3960, 0.3102, 0.3769, 0.4275,&
       &0.3931, spread(0.4842,1,2), 0.3690, 0.3222, spread(0.5494,1,2), 0.3222,&
       &0.2679, 0.6178, 0.3625, 0.3402, 0.3751, 0.5107,&
       &0.3328, spread(0.5357,1,5), 0.236, 0.5357, spread(0.4842,1,4), spread(0.5357,1,6)]


  ! DATA STATEMENTS FOR VARIABLES IN VARCOM COMMON BLOCK.

  !   HTT1 IS USED TO STORE THE HEIGHT DUBBING COEFFICIENTS FOR TREES
  !   LESS THAN 5.0" DBH.

  real, parameter :: BLKDAT_HTT1_OP(MAXSP_OP,9) = reshape([real :: &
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

       &spread(0.0,1,156)], [MAXSP_OP,9])

  ! PN: native initialization tables.

  ! TYPE DECLARATIONS AND COMMON STATEMENT FOR CONTROL VARIABLES.

  real, parameter :: BLKDAT_COR2_PN(MAXSP) = [real :: &
       &spread(1.,1,(MAXSP))]

  real, parameter :: BLKDAT_HCOR2_PN(MAXSP) = [real :: &
       &spread(1.,1,(MAXSP))]

  real, parameter :: BLKDAT_RCOR2_PN(MAXSP) = [real :: &
       &spread(1.0,1,(MAXSP))]

  real, parameter :: BLKDAT_BKRAT_PN(MAXSP) = [real :: &
       &spread(0.,1,(MAXSP))]


  ! COMMON STATEMENT FOR ESCOMN VARIABLE

  real, parameter :: BLKDAT_XMIN_PN(MAXSP_PN) = [real :: &
       &1.0, spread(1.5,1,2), spread(1.0,1,7), 1.4, spread(1.0,1,3), 1.3, 1.5,&
       &spread(1.0,1,13), 1.5, spread(1.0,1,9)]

  integer, parameter :: BLKDAT_ISPSPE_PN(NSPSPE_PN) = [integer :: &
       &17,21,22,23,24,25,26,27,28,33,34,35,36,37]

  real, parameter :: BLKDAT_HHTMAX_PN(MAXSP_PN) = [real :: &
       &spread(20.0,1,21),50.0,spread(20.0,1,17)]

  real, parameter :: BLKDAT_DBHMID_PN(NDBHCL) = [real :: &
       &1.0,3.0,5.0,7.0,9.0,12.0,16.0,20.0,24.0,28.0]

  real, parameter :: BLKDAT_BNORML_PN(20) = [real :: &
       &spread(1.0,1,3),1.046,1.093,1.139,1.186,1.232,1.278,1.325,1.371,&
       &1.418,1.464,1.510,1.557,1.603,1.649,1.696,1.742,1.789]

  integer, parameter :: BLKDAT_IFORCD_PN(MXFRCDS_PN) = [integer :: &
       &0,  0,  0,  0,  0,  0,  0,  0,  0,  0,&
       &0,  0,  0,  0,  0,  0,  0,  0,  0,  0]

  integer, parameter :: BLKDAT_IFORST_PN(MXFRCDS_PN) = [integer :: &
       &0,  0,  0,  0,  0,  0,  0,  0,  0,  0,&
       &0,  0,  0,  0,  0,  0,  0,  0,  0,  0]


  !     OCURHT ZEROES OUT PROBABILITIES WHICH CANNOT OCCUR BY DEFINITION.

  real, parameter :: BLKDAT_OCURHT_PN(16,MAXSP_PN) = reshape([real :: &
       &spread(0.0,1,(16)*(MAXSP_PN))], [16,MAXSP_PN])


  !     OCURNF ZEROES OUT PROBABILITIES ON NATIONAL FORESTS BY SPECIES.

  real, parameter :: BLKDAT_OCURNF_PN(20,MAXSP_PN) = reshape([real :: &
       &spread(0.0,1,(20)*(MAXSP_PN))], [20,MAXSP_PN])

  integer, parameter :: BLKDAT_JTYPE_PN(122) = [integer :: &
       &130,170,250,260,280,290,310,320,330,420,&
       &470,510,520,530,540,550,570,610,620,640,&
       &660,670,680,690,710,720,730,830,850,999,spread(0,1,92)]

  character(len=4), parameter :: BLKDAT_NSP_PN(MAXSP_PN,3) = reshape([character(len=4) :: &
       &'SF1','WF1','GF1','AF1','RF1','SS1','NF1','YC1',&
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
       &'LL3','WB3','KP3','PY3','DG3','HT3','CH3','WI3','__3','OT3'], [MAXSP_PN,3])


  ! COMMON STATEMENT FOR COEFFS VARIABLES

  !   HT1 AND HT2 ARE HEIGHT DUBBING COEFFICIENTS FOR TREES 5.0" DBH
  !   AND LARGER.

  real, parameter :: BLKDAT_HT1_PN(MAXSP_PN) = [real :: &
       &5.487, spread(5.308,1,2), spread(5.313,1,2), 5.517, 5.327, 5.143, spread(5.188,1,2), 4.865,&
       &5.333, spread(5.382,1,2), 5.333, 5.563, 5.3401, 5.233, 5.355, 5.081,&
       &4.700, 4.875, spread(5.152,1,7), spread(5.188,1,4), spread(5.152,1,6)]

  real, parameter :: BLKDAT_HT2_PN(MAXSP_PN) = [real :: &
       &-16.701, spread(-13.624,1,2), spread(-15.321,1,2), -17.944, -15.450, -13.497,&
       &spread(-13.801,1,2), -9.305, -17.762, spread(-15.866,1,2), -17.762, -16.475,&
       &-15.9354, -14.737, -13.878, -13.430, -6.326, -8.639,&
       &spread(-13.576,1,7), spread(-13.801,1,4), spread(-13.576,1,6)]


  !  SIGMAR VALUES FOR SF,SS,DF,RC,WH,RA MULTIPLIED BY .75
  !  TO CORRECT FOR BIAS IN THE FITTING PROCEDURE.
  !  **REFIT CHANGES SPCS SS,DF,RC,WH (1,6,16,18,19) DMD 060396
  !  **REFIT OF WO(28) by GOULD&HARRINGTON ESM 041910

  real, parameter :: BLKDAT_SIGMAR_PN(MAXSP_PN) = [real :: &
       &0.3428, spread(0.4390,1,2), 0.3960, 0.3102, 0.3769, 0.4275,&
       &0.3931, spread(0.4842,1,2), 0.3690, 0.3222, spread(0.5494,1,2), 0.3222,&
       &0.2679, 0.6178, 0.3625, 0.3402, 0.3751, 0.5107,&
       &0.3328, spread(0.5357,1,5), 0.236, 0.5357, spread(0.4842,1,4), spread(0.5357,1,6)]


  ! DATA STATEMENTS FOR VARIABLES IN VARCOM COMMON BLOCK.

  !   HTT1 IS USED TO STORE THE HEIGHT DUBBING COEFFICIENTS FOR TREES
  !   LESS THAN 5.0" DBH.

  real, parameter :: BLKDAT_HTT1_PN(MAXSP_PN,9) = reshape([real :: &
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

       &spread(0.0,1,156)], [MAXSP_PN,9])

  ! SN: native initialization tables.

  ! TYPE DECLARATIONS AND COMMON STATEMENT FOR CONTROL VARIABLES.

  real, parameter :: BLKDAT_COR2_SN(MAXSP) = [real :: &
       &spread(1.,1,(MAXSP))]

  real, parameter :: BLKDAT_HCOR2_SN(MAXSP) = [real :: &
       &spread(1.,1,(MAXSP))]

  real, parameter :: BLKDAT_RCOR2_SN(MAXSP) = [real :: &
       &spread(1.0,1,(MAXSP))]

  real, parameter :: BLKDAT_BKRAT_SN(MAXSP) = [real :: &
       &spread(0.,1,(MAXSP))]


  ! COMMON STATEMENT FOR ESCOMN VARIABLE

  real, parameter :: BLKDAT_XMIN_SN(MAXSP_SN) = [real :: &
       &0.50, 2.08, 0.50, 1.00, 1.32, 2.51, 0.50, 2.53, 2.75, 0.50,&
       &5.05, 0.50, 4.70, 0.50, 1.33, 1.33, 0.66, 2.40, 1.35, 1.35,&
       &2.03, 0.50, 0.50, 0.50, 0.50, 2.08, 0.51, 0.63, 2.08, 2.08,&
       &2.08, 2.08, 0.50, 0.50, 0.50, 0.92, 0.50, 5.98, 0.94, 2.08,&
       &0.50, 3.28, 3.28, 1.33, 0.89, 1.53, 1.38, 3.59, 3.59, 3.59,&
       &2.08, 2.08, 4.15, 3.59, 3.59, 2.08, 2.08, 2.08, 0.89, 0.50,&
       &0.50, 0.50, 1.38, 1.38, 1.38, 0.50, 2.75, 2.75, 0.50, 2.75,&
       &0.50, 1.38, 0.50, 1.38, 1.38, 0.50, 2.75, 1.38, 0.50, 5.98,&
       &4.70, 2.08, 0.55, 0.50, 0.50, 0.50, 0.50, 2.08, 2.08, 2.08]

  real, parameter :: BLKDAT_DBHMID_SN(NDBHCL) = [real :: &
       &1.0,3.0,5.0,7.0,9.0,12.0,16.0,20.0,24.0,28.0]

  integer, parameter :: BLKDAT_ISPSPE_SN(NSPSPE_SN) = [integer :: &
       &5,15,16,18,19,20,21,22,23,24,25,26,27,28,29,30,31,32,33,&
       &34,35,36,37,38,39,40,41,42,43,44,45,46,47,48,49,50,51,&
       &52,53,54,55,56,57,59,60,61,62,63,64,65,66,67,68,69,70,&
       &71,72,73,74,75,76,77,78,79,80,81,82,83,84,85,86,87]

  real, parameter :: BLKDAT_BNORML_SN(20) = [real :: &
       &spread(1.0,1,3),1.046,1.093,1.139,1.186,1.232,&
       &1.278,1.325,1.371,1.418,1.464,1.510,1.557,1.603,1.649,1.696,&
       &1.742,1.789]

  real, parameter :: BLKDAT_HHTMAX_SN(MAXSP_SN) = [real :: &
       &23.0,27.0,spread(21.0,1,2),22.0,20.0,24.0,&
       &spread(18.0,1,2),17.0,22.0,&
       &spread(20.0,1,9),&
       &spread(20.0,1,10),&
       &spread(20.0,1,10),&
       &spread(20.0,1,10),&
       &spread(20.0,1,10),&
       &spread(20.0,1,10),&
       &spread(20.0,1,10),&
       &spread(20.0,1,10)]

  integer, parameter :: BLKDAT_IFORCD_SN(MXFRCDS_SN) = [integer :: &
       &103,104,105,106,621,110,113,114,116,117,&
       &118,109,111,112,412,402,108,102,115,  0]

  integer, parameter :: BLKDAT_IFORST_SN(MXFRCDS_SN) = [integer :: &
       &3,  4,  5,  4,  7, 10,  4, 14, 16, 17,&
       &4,  9, 11, 12, 19, 20, 11,  9, 12,  4]


  !     OCURHT ZEROES OUT PROBABILITIES WHICH CANNOT OCCUR BY DEFINITION.

  real, parameter :: BLKDAT_OCURHT_SN(16,2) = reshape([real :: &
       &spread(0.0,1,(16)*(2))], [16,2])


  !     OCURNF ZEROES OUT PROBABILITIES ON NATIONAL FORESTS BY SPECIES.

  real, parameter :: BLKDAT_OCURNF_SN(20,2) = reshape([real :: &
       &spread(0.,1,(20)*(2))], [20,2])

  integer, parameter :: BLKDAT_JTYPE_SN(122) = [integer :: &
       &10,100,110,130,140,160,170,180,190,200,&
       &210,220,230,250,260,280,290,310,320,330,&
       &340,350,360,370,380,400,410,420,430,440,&
       &450,460,470,480,500,501,502,505,506,510,&
       &515,516,520,529,530,540,545,550,555,560,&
       &565,570,575,579,590,600,610,620,630,635,&
       &640,650,660,670,675,680,685,690,700,701,&
       &710,720,730,740,750,770,780,790,800,810,&
       &820,830,840,850,860,870,890,900,910,920,&
       &925,930,940,950,999,spread(0,1,27)]

  character(len=4), parameter :: BLKDAT_NSP_SN(90,3) = reshape([character(len=4) :: &
       &'FR1','JU1','PI1','PU1','SP1','SA1','SR1','LL1',&
       &'TM1','PP1','PD1','WP1','LP1','VP1','BY1','PC1','HM1','FM1',&
       &'BE1','RM1','SV1','SM1','BU1','BB1','SB1','AH1','HI1','CA1',&
       &'HB1','RD1','DW1','PS1','AB1','AS1','WA1','BA1','GA1','HL1',&
       &'LB1','HA1','HY1','BN1','WN1','SU1','YP1','MG1','CT1','MS1',&
       &'MV1','ML1','AP1','MB1','WT1','BG1','TS1','HH1','SD1','RA1',&
       &'SY1','CW1','BT1','BC1','WO1','SO1','SK1','CB1','TO1','LK1',&
       &'OV1','BJ1','SN1','CK1','WK1','CO1','RO1','QS1','PO1','BO1',&
       &'LO1','BK1','WI1','SS1','BD1','EL1','WE1','AE1','RL1','OS1',&
       &'OH1','OT1',&
       &'FR2','JU2','PI2','PU2','SP2','SA2','SR2','LL2',&
       &'TM2','PP2','PD2','WP2','LP2','VP2','BY2','PC2','HM2','FM2',&
       &'BE2','RM2','SV2','SM2','BU2','BB2','SB2','AH2','HI2','CA2',&
       &'HB2','RD2','DW2','PS2','AB2','AS2','WA2','BA2','GA2','HL2',&
       &'LB2','HA2','HY2','BN2','WN2','SU2','YP2','MG2','CT2','MS2',&
       &'MV2','ML2','AP2','MB2','WT2','BG2','TS2','HH2','SD2','RA2',&
       &'SY2','CW2','BT2','BC2','WO2','SO2','SK2','CB2','TO2','LK2',&
       &'OV2','BJ2','SN2','CK2','WK2','CO2','RO2','QS2','PO2','BO2',&
       &'LO2','BK2','WI2','SS2','BD2','EL2','WE2','AE2','RL2','OS2',&
       &'OH2','OT2',&
       &'FR3','JU3','PI3','PU3','SP3','SA3','SR3','LL3',&
       &'TM3','PP3','PD3','WP3','LP3','VP3','BY3','PC3','HM3','FM3',&
       &'BE3','RM3','SV3','SM3','BU3','BB3','SB3','AH3','HI3','CA3',&
       &'HB3','RD3','DW3','PS3','AB3','AS3','WA3','BA3','GA3','HL3',&
       &'LB3','HA3','HY3','BN3','WN3','SU3','YP3','MG3','CT3','MS3',&
       &'MV3','ML3','AP3','MB3','WT3','BG3','TS3','HH3','SD3','RA3',&
       &'SY3','CW3','BT3','BC3','WO3','SO3','SK3','CB3','TO3','LK3',&
       &'OV3','BJ3','SN3','CK3','WK3','CO3','RO3','QS3','PO3','BO3',&
       &'LO3','BK3','WI3','SS3','BD3','EL3','WE3','AE3','RL3','OS3',&
       &'OH3','OT3'], [90,3])


  !     SPECIES LIST FOR SOUTHERN VARIANT.

  !    1 = FIR (FR)                      ABIES
  !    2 = REDCEDAR (JU)                 JUNIPERUS
  !    3 = SPRUCE (PI)                   PICEA
  !    4 = SAND PINE (PU)                PINUS CLAUSA
  !    5 = SHORTLEAF PINE (SP)           PINUS ECHINATA
  !    6 = SLASH PINE (SA)               PINUS ELLIOTTII
  !    7 = SPRUCE PINE (SR)              PINUS GLABRA
  !    8 = LONGLEAF PINE (LL)            PINUS PALUSTRIS
  !    9 = TABLE MOUNTAIN PINE (TM)      PINUS PUNGENS
  !    10 = PITCH PINE (PP)              PINUS RIGIDA
  !    11 = POND PINE (PD)               PINUS SEROTINA
  !    12 = EASTERN WHITE PINE (WP)      PINUS STROBUS
  !    13 = LOBLOLLY PINE (LP)           PINUS TAEDA
  !    14 = VIRGINIA PINE (VP)           PINUS VIRGINIANA
  !    15 = BALD CYPRESS (BY)            TAXODIUM DISTICHUM
  !    16 = POND CYPRESS (PC)            TAXODIUM ASCENDENS
  !    17 = HEMLOCK (HM)                 TSUGA
  !    18 = FLORIDA MAPLE (FM)           ACER BARBATUM
  !    19 = BOXELDER (BE)                ACER NEGUNDO
  !    20 = RED MAPLE (RM)               ACER RUBRUM
  !    21 = SILVER MAPLE (SV)            ACER SACCHARINUM
  !    22 = SUGAR MAPLE (SM)             ACER SACCHARUM
  !    23 = BUCKEYE (BU)                 AESCULUS
  !    24 = BIRCH (BB)                   BETULA
  !    25 = SWEET BIRCH (SB)             BETULA LENTA
  !    26 = AMERICAN HORNBEAM (AH)       CARPINUS CAROLINIANA
  !    27 = HYBRID HICKORY (HI)          CARYA
  !    28 = CATALPA (CA)                 CATALPA
  !    29 = HACKBERRY (HB)               CELTIS
  !    30 = EASTERN REDBUD (RD)          CERCIS CANADENSIS
  !    31 = FLOWERING DOGWOOD (DW)       CORNUS FLORIDA
  !    32 = COMMON PERSIMMON (PS)        DIOSPYROS VIRGINIANA
  !    33 = AMERICAN BEECH (AB)          FAGUS GRANDIFOLIA
  !    34 = ASH (AS)                     FRAXINUS
  !    35 = WHITE ASH (WA)               FRAXINUS AMERICANA
  !    36 = BLACK ASH (BA)               FRAXINUS NIGRA
  !    37 = GREEN ASH (GA)               FRAXINUS PENNSYLVANICA
  !    38 = HONEYLOCUST (HL)             GLEDITSIA TRIACANTHOS
  !    39 = LOBLOLLY BAY (LB)            GORDONIA LASIANTHUS
  !    40 = SILVERBELL (HA)              HALESIA
  !    41 = AMERICAN HOLLY (HY)          ILEX OPACA
  !    42 = BUTTERNUT (BN)               JUGLANS CINEREA
  !    43 = BLACK WALNUT (WN)            JUGLANS NIGRA
  !    44 = SWEETGUM (SU)                LIQUIDAMBAR STYRACIFLUA
  !    45 = TULIPTREE (YP)               LIRIODENDRON TULIPIFERA
  !    46 = MAGNOLIA (MG)                MAGNOLIA
  !    47 = CUCUMBER TREE (CT)           MAGNOLIA ACUMINATA
  !    48 = SOUTHERN MAGNOLIA (MS)       MAGNOLIA GRANDIFLORA
  !    49 = SWEETBAY (MV)                MAGNOLIA VIRGINIANA
  !    50 = BIGLEAF MAGNOLIA (ML)        MAGNOLIA MACROPHYLLA
  !    51 = APPLE (AP)                   MALUS
  !    52 = MULBERRY (MB)                MORUS
  !    53 = WATER TUPELO (WT)            NYSSA AQUATICA
  !    54 = BLACKGUM (BG)                NYSSA SYLVATICA
  !    55 = SWAMP TUPELO (TS)            NYSSA BIFLORA
  !    56 = HOPHORNBEAM (HH)             OSTRYA VIRGINIANA
  !    57 = SOURWOOD (SD)                OXYDENDRUM ARBOREUM
  !    58 = REDBAY (RA)                  PERSEA BORBONIA
  !    59 = AMERICAN SYCAMORE (SY)       PLATANUS OCCIDENTALIS
  !    60 = COTTONWOOD (CW)              POPULUS
  !    61 = BIGTOOTH ASPEN (BT)          POPULUS GRANDIDENTATA
  !    62 = BLACK CHERRY (BC)            PRUNUS SEROTINA
  !    63 = WHITE OAK (WO)               QUERCUS ALBA
  !    64 = SCARLET OAK (SO)             QUERCUS COCCINEA
  !    65 = SOUTHERN RED OAK (SK)        QUERCUS FALCATA
  !    66 = CHERRYBARK OAK (CB)          QUERCUS PAGODA
  !    67 = TURKEY OAK (TO)              QUERCUS LAEVIS
  !    68 = LAUREL OAK (LK)              QUERCUS LAURIFOLIA
  !    69 = OVERCUP OAK (OV)             QUERCUS LYRATA
  !    70 = BLACKJACK OAK (BJ)           QUERCUS MARILANDICA
  !    71 = SWAMP CHESTNUT OAK (SN)      QUERCUS MICHAUXII
  !    72 = CHINKAPIN OAK (CK)           QUERCUS MUEHLENBERGII
  !    73 = WATER OAK (WK)               QUERCUS NIGRA
  !    74 = CHESTNUT OAK (CO)            QUERCUS PRINUS
  !    75 = NORTHERN RED OAK (RO)        QUERCUS RUBRA
  !    76 = SHUMARD OAK (QS)             QUERCUS SHUMARDII
  !    77 = POST OAK (PO)                QUERCUS STELLATA
  !    78 = BLACK OAK (BO)               QUERCUS VELUTINA
  !    79 = LIVE OAK (LO)                QUERCUS VIRGINIANA
  !    80 = BLACK LOCUST (BK)            ROBINIA PSUEDOACACIA
  !    81 = WILLOW (WI)                  SALIX
  !    82 = SASSAFRAS (SS)               SASSAFRAS ALBIDUM
  !    83 = BASSWOOD (BD)                TILIA
  !    84 = ELM (EL)                     ULMUS
  !    85 = WINGED ELM (WE)              ULMUS ALATA
  !    86 = AMERICAN ELM (AE)            ULMUS AMERICANA
  !    87 = SLIPPERY ELM (RL)            ULMUS RUBRA
  !    88 = OTHER SOFTWOOD (OS)
  !    89 = OTHER HARDWOOD (OH)
  !    90 = OTHER SPECIES(OT)

  !   THE HT-DBH COEFFICIENTS ARE ASSIGNED IN THE **SITSET ROUTINE

  !  RESIDUAL ERROR ESTIMATES WERE MULTIPLIED BY 0.75 TO APPROXIMATE
  !  CORRECTION FOR MEASUREMENT ERROR; 5/10/91--WRW.

  real, parameter :: BLKDAT_SIGMAR_SN(MAXSP_SN) = [real :: &
       &0.451100,   0.529700,   0.451100,   0.542800,   0.498700,&
       &0.525100,   0.436700,   0.441000,   0.469300,   0.552500,&
       &0.592100,   0.493700,   0.468700,   0.469300,   0.551100,&
       &0.626700,   0.451100,   0.563200,   0.560800,   0.593000,&
       &0.593000,   0.475500,   0.537300,   0.569600,   0.569600,&
       &0.603200,   0.499300,   0.440100,   0.527600,   0.545300,&
       &0.538200,   0.516000,   0.480500,   0.595800,   0.422800,&
       &0.485600,   0.485600,   0.468200,   0.590800,   0.599600,&
       &0.546900,   0.571000,   0.571000,   0.577900,   0.518100,&
       &0.572700,   0.512600,   0.570300,   0.572700,   0.570300,&
       &0.505600,   0.505600,   0.569800,   0.535600,   0.588800,&
       &0.577300,   0.504700,   0.568700,   0.557000,   0.440100,&
       &0.440100,   0.578100,   0.440700,   0.382700,   0.430500,&
       &0.400000,   0.495700,   0.558600,   0.465900,   0.464900,&
       &0.491300,   0.505600,   0.466400,   0.429300,   0.404800,&
       &0.407400,   0.485300,   0.421900,   0.663500,   0.518700,&
       &0.450800,   0.450400,   0.549600,   0.644700,   0.528600,&
       &0.536400,   0.535000,   0.529700,   0.577300,   0.557600]

  ! SO: native initialization tables.

  ! Variables
  real, parameter :: BLKDAT_BKRAT_SO(MAXSP) = [real :: &
       &spread(0.,1,(MAXSP))]

  real, parameter :: BLKDAT_COR2_SO(MAXSP) = [real :: &
       &spread(1.,1,(MAXSP))]

  real, parameter :: BLKDAT_HCOR2_SO(MAXSP) = [real :: &
       &spread(1.,1,(MAXSP))]

  real, parameter :: BLKDAT_RCOR2_SO(MAXSP) = [real :: &
       &spread(1.0,1,(MAXSP))]


  !     DATA STATEMENT FOR ESCOMN

  real, parameter :: BLKDAT_XMIN_SO(MAXSP_SO) = [real :: &
       &1.0, 1.0, 1.5, 1.5, 0.5, 0.5, 1.5, 0.5, 0.8, 1.3,&
       &0.5, 1.5, 0.8, 0.5, 1.0, 1.0, 1.0, 0.5, 1.0, 1.0,&
       &1.0, 1.0, 1.0, 6.0, 1.0, 1.0, 1.5, 1.0, 1.0, 1.0,&
       &1.0,1.5,1.0]

  real, parameter :: BLKDAT_DBHMID_SO(NDBHCL) = [real :: &
       &1.0, 3.0, 5.0, 7.0, 9.0, 12.0, 16.0, 20.0, 24.0,&
       &28.0]

  integer, parameter :: BLKDAT_ISPSPE_SO(NSPSPE_SO) = [integer :: &
       &20,21,22,23,24,25,26,27,28,29,31]

  real, parameter :: BLKDAT_BNORML_SO(20) = [real :: &
       &spread(1.0,1,3),1.046,1.093,1.139,1.186,1.232,&
       &1.278,1.325,1.371,1.418,1.464,1.510,1.557,1.603,1.649,1.696,&
       &1.742,1.789]

  real, parameter :: BLKDAT_HHTMAX_SO(MAXSP_SO) = [real :: &
       &23.0,27.0,21.0,21.0,22.0,20.0,20.0,18.0,20.0,17.0,&
       &6.0,21.0,20.0,21.0,20.0,23.0,27.0,22.0,20.0,20.0,&
       &20.0,50.0,20.0,16.0,20.0,20.0,20.0,20.0,20.0,20.0,&
       &20.0,21.0,20.0]

  integer, parameter :: BLKDAT_IFORCD_SO(MXFRCDS_SO) = [integer :: &
       &103,104,105,106,621,110,113,114,116,117,&
       &118,109,111,112,412,402,108,102,115,  0]

  integer, parameter :: BLKDAT_IFORST_SO(MXFRCDS_SO) = [integer :: &
       &3,  4,  5,  4,  7, 10,  4, 14, 16, 17,&
       &4,  9, 11, 12, 19, 20, 11,  9, 12,  4]


  !     OCURHT ZEROES OUT PROBABILITIES WHICH CANNOT OCCUR BY DEFINITION.
  real, parameter :: BLKDAT_OCURHT_SO(16,MAXSP_SO) = reshape([real :: &
       &0.0,0.0,0.0,0.0,1.0,1.0,1.0,1.0,1.0,1.0,0.0,1.0,1.0,0.0,1.0,0.0,&
       &spread(1.0,1,13),                                             0.0,1.0,0.0,&
       &spread(1.0,1,15), 0.0,&
       &0.0,0.0,0.0,0.0,1.0,1.0,1.0,1.0,1.0,1.0,1.0,1.0,1.0,1.0,1.0,0.0,&
       &spread(0.0,1,9),1.0,spread(0.0,1,6),&
       &0.0,0.0,0.0,0.0,0.0,0.0,0.0,0.0,1.0,1.0,0.0,0.0,0.0,0.0,0.0,0.0,&
       &spread(1.0,1,16),&
       &0.0,0.0,0.0,0.0,1.0,1.0,1.0,1.0,1.0,1.0,1.0,1.0,1.0,1.0,1.0,1.0,&
       &0.0,0.0,0.0,0.0,1.0,1.0,1.0,0.0,1.0,1.0,1.0,1.0,1.0,1.0,1.0,1.0,&
       &1.0,1.0,1.0,1.0,1.0,1.0,1.0,1.0,1.0,spread(0.0,1,7),            spread(0.0,1,16),&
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
       &spread(0.0,1,16),&
       &spread(0.0,1,16),&
       &spread(0.0,1,16),&
       &spread(0.0,1,16)], [16,MAXSP_SO])


  !     OCURNF ZEROES OUT PROBABILITIES ON NATIONAL FORESTS BY SPECIES.

  real, parameter :: BLKDAT_OCURNF_SO(20,MAXSP_SO) = reshape([real :: &
       &0.,0.,0.,1.,1.,0.,1.,0.,0.,1.,spread(0.0,1,3),   1.,0.,1.,0.,0.,0.,0.,&
       &0.,0.,spread(1.0,1,3),   0.,1.,0.,1.,1.,spread(0.0,1,3),   1.,0.,1.,1.,0.,1.,0.,&
       &0.,0.,spread(1.0,1,3),   0.,1.,0.,spread(1.0,1,4),      0.,1.,0.,1.,1.,0.,1.,1.,&
       &0.,0.,spread(1.0,1,3),   0.,1.,0.,0.,1.,spread(0.0,1,3),   1.,0.,1.,1.,0.,1.,1.,&
       &spread(0.0,1,3),   1.,1.,0.,1.,spread(0.0,1,6),            1.,0.,1.,spread(0.0,1,4),&
       &spread(0.0,1,3),   1.,1.,0.,1.,spread(0.0,1,6),            1.,0.,1.,1.,spread(0.0,1,3),&
       &0.,0.,spread(1.0,1,3),   0.,1.,0.,spread(1.0,1,4),      0.,1.,0.,1.,1.,0.,1.,1.,&
       &0.,0.,spread(1.0,1,3),   0.,1.,0.,spread(1.0,1,4),      0.,1.,0.,1.,1.,0.,1.,1.,&
       &0.,0.,spread(1.0,1,3),   0.,1.,0.,spread(1.0,1,4),      0.,1.,0.,1.,1.,0.,1.,1.,&
       &0.,0.,spread(1.0,1,3),0.,1.,0.,1.,spread(0.0,1,4),1.,0.,1.,1.,0.,1.,1.,  spread(0.0,1,20),&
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
       &spread(0.0,1,20),&
       &spread(0.0,1,20),&
       &spread(0.0,1,20),&
       &spread(0.0,1,20)], [20,MAXSP_SO])

  integer, parameter :: BLKDAT_JTYPE_SO(122) = [integer :: &
       &130,170,250,260,280,290,310,320,330,420,&
       &470,510,520,530,540,550,570,610,620,640,&
       &660,670,680,690,710,720,730,830,850,999,spread(0,1,92)]

  character(len=4), parameter :: BLKDAT_NSP_SO(MAXSP_SO,3) = reshape([character(len=4) :: &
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
       &'MB3','OS3','OH3'], [MAXSP_SO,3])

  real, parameter :: BLKDAT_SIGMAR_SO(MAXSP_SO) = [real :: &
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

  real, parameter :: BLKDAT_HT1_SO(MAXSP_SO) = [real :: &
       &0.0000,   0.0000,   0.0000,   0.0000,   0.0000,&
       &0.0000,   0.0000,   0.0000,   5.2973,   0.0000,&
       &3.2000,   0.0000,   0.0000,    5.032,   5.3270,&
       &4.1920,    4.961,    4.896,   5.2980,   5.1880,&
       &5.1520,   4.8860,   4.7000,   4.4421,   5.1520,&
       &5.1520,   3.8314,   5.1520,   5.1520,   5.1520,&
       &5.1520,   0.0000,   5.1520]

  real, parameter :: BLKDAT_HT2_SO(MAXSP_SO) = [real :: &
       &0.0000,   0.0000,   0.0000,   0.0000,   0.0000,&
       &0.0000,   0.0000,   0.0000, -17.2042,   0.0000,&
       &-5.0000,   0.0000,   0.0000,  -10.482, -15.4500,&
       &-5.1651,   -8.247,   -8.391, -13.2400, -13.8010,&
       &-13.5760,  -8.7920,  -6.3260,  -6.5405, -13.5760,&
       &-13.5760,  -4.8221, -13.5760, -13.5760, -13.5760,&
       &-13.5760,   0.0000, -13.5760]


  !     DATA STATEMENTS FOR VARIABLES IN VARCOM COMMON BLOCK IN THE
  !     FOLLOWING DATA STATEMENTS, DF IS USED FOR OT, AND WF FOR RC

  real, parameter :: BLKDAT_HTT1_SO(MAXSP_SO,9) = reshape([real :: &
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
       &4.9767, 5.0796, 4.9767,&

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
       &0.0000, 5.1560, 0.0000,&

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
       &0.0000, 5.1560, 0.0000,&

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
       &0.0000, 5.0594, 0.0000,&

       &4.7886, 5.0176, 5.0594, 4.7776, 4.8901,&
       &4.7459, 4.6312, 5.2149, 0.0000, 4.5112,&
       &0.0000, 4.7776, 5.0146, 0.0000, 0.0000,&
       &0.0000, 0.0000, 0.0000, 0.0000, 0.0000,&
       &0.0000, 0.0000, 0.0000, 0.0000, 0.0000,&
       &0.0000, 0.0000, 0.0000, 0.0000, 0.0000,&
       &0.0000, 5.0594, 0.0000], [MAXSP_SO,9])


  !  THE HTT2 ARRAY IS USED FOR SO11 SPECIES ONLY

  real, parameter :: BLKDAT_HTT2_SO(MAXSP_SO,9) = reshape([real :: &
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
       &0.0000, -9.9304,  0.0000,&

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
       &0.0000,-12.7011,  0.0000,&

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
       &0.0000,-12.7011,  0.0000,&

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
       &0.0000,-12.0763,  0.0000,&

       &-10.2263,-13.3096,-12.0763,-10.8669,-11.7015,&
       &-13.1891, -8.7243,-14.2828,  0.0000, -9.9229,&
       &0.0000,-10.8669,-13.6008,  0.0000,  0.0000,&
       &0.0000,  0.0000,  0.0000,  0.0000,  0.0000,&
       &0.0000,  0.0000,  0.0000,  0.0000,  0.0000,&
       &0.0000,  0.0000,  0.0000,  0.0000,  0.0000,&
       &0.0000,-12.0763,  0.0000], [MAXSP_SO,9])

  ! TT: native initialization tables.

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

  real, parameter :: BLKDAT_BKRAT_TT(MAXSP) = [real :: &
       &spread(0.,1,(MAXSP))]


  !     TYPE DECLARATIONS AND COMMON STATEMENT FOR CONTROL VARIABLES.

  real, parameter :: BLKDAT_COR2_TT(MAXSP) = [real :: &
       &spread(1.,1,(MAXSP))]

  real, parameter :: BLKDAT_HCOR2_TT(MAXSP) = [real :: &
       &spread(1.,1,(MAXSP))]

  real, parameter :: BLKDAT_RCOR2_TT(MAXSP) = [real :: &
       &spread(1.0,1,(MAXSP))]


  ! COMMON STATEMENT FOR ESCOMN VARIABLE.

  real, parameter :: BLKDAT_XMIN_TT(MAXSP_TT) = [real :: &
       &1.0, 1.0, 1.0, 0.5, 0.5, 6.0, 1.0, 0.5, 0.5, 1.0,&
       &0.5, 0.5, 0.5, 6.0, 3.0, 0.5, 0.5, 3.0]

  real, parameter :: BLKDAT_DBHMID_TT(NDBHCL) = [real :: &
       &1.0,3.0,5.0,7.0,9.0,12.0,16.0,20.0,24.0,28.0]

  integer, parameter :: BLKDAT_ISPSPE_TT(NSPSPE_TT) = [integer :: &
       &6,13,14,15]

  real, parameter :: BLKDAT_BNORML_TT(20) = [real :: &
       &spread(1.0,1,3),1.046,1.093,1.139,1.186,1.232,&
       &1.278,1.325,1.371,1.418,1.464,1.510,1.557,1.603,1.649,1.696,&
       &1.742,1.789]

  real, parameter :: BLKDAT_HHTMAX_TT(MAXSP_TT) = [real :: &
       &23.0, 27.0, 21.0,  6.0, 18.0, 20.0, 24.0, 18.0, 18.0, 17.0,&
       &6.0,  6.0,  6.0, 16.0, 16.0,  6.0, 22.0, 16.0]

  integer, parameter :: BLKDAT_IFORCD_TT(MXFRCDS_TT) = [integer :: &
       &103,104,105,106,621,110,113,114,116,117,&
       &118,109,111,112,412,402,108,102,115,  0]

  integer, parameter :: BLKDAT_IFORST_TT(MXFRCDS_TT) = [integer :: &
       &3,  4,  5,  4,  7, 10,  4, 14, 16, 17,&
       &4,  9, 11, 12, 19, 20, 11,  9, 12,  4]


  !     OCURHT ZEROES OUT PROBABILITIES WHICH CANNOT OCCUR BY DEFINITION.
  !     (DIMENSIONED (16,MAXSP) WITH THE 16 BEING THE HABITAT TYPE GROUP
  !      AS SHOWN IN TABLE 3, PG 6, GTR INT-279) WHICH DOES NOT PERTAIN
  !      TO THE TT VARIANT)

  real, parameter :: BLKDAT_OCURHT_TT(16,MAXSP_TT) = reshape([real :: &
       &spread(0.0,1,(16)*(MAXSP_TT))], [16,MAXSP_TT])


  !     OCURNF ZEROES OUT PROBABILITIES ON NATIONAL FORESTS BY SPECIES.
  !     (DIMENSIONED 20,MAXSP WITH THE 20 BEING 20 FOREST CODES SHOWN
  !      IN ARRAY IFORCD ABOVE AND MAPPED AS SHOWN IN ARRAY IFORST)

  real, parameter :: BLKDAT_OCURNF_TT(20,MAXSP_TT) = reshape([real :: &
       &spread(0.0,1,(20)*(MAXSP_TT))], [20,MAXSP_TT])

  integer, parameter :: BLKDAT_JTYPE_TT(122) = [integer :: &
       &130,170,250,260,280,290,310,320,330,420,&
       &470,510,520,530,540,550,570,610,620,640,&
       &660,670,680,690,710,720,730,830,850,999,spread(0,1,92)]

  character(len=4), parameter :: BLKDAT_NSP_TT(MAXSP_TT,3) = reshape([character(len=4) :: &
       &'WB1','LM1','DF1','PM1','BS1','AS1','LP1','ES1','AF1','PP1',&
       &'UJ1','RM1','BI1','MM1','NC1','MC1','OS1','OH1',&
       &'WB2','LM2','DF2','PM2','BS2','AS2','LP2','ES2','AF2','PP2',&
       &'UJ2','RM2','BI2','MM2','NC2','MC2','OS2','OH2',&
       &'WB3','LM3','DF3','PM3','BS3','AS3','LP3','ES3','AF3','PP3',&
       &'UJ3','RM3','BI3','MM3','NC3','MC3','OS3','OH3'], [MAXSP_TT,3])


  ! COMMON STATEMENT FOR COEFFS VARIABLES

  real, parameter :: BLKDAT_HT1_TT(MAXSP_TT) = [real :: &
       &4.1920,  4.1920,  4.5175,  3.2000,  4.5822,&
       &4.4625,  4.4625,  4.5822,  4.3603,   4.993,&
       &3.2000,  3.2000,  4.7000,  4.4421,  4.4421,&
       &5.1520,  4.1920,  4.4421]

  real, parameter :: BLKDAT_HT2_TT(MAXSP_TT) = [real :: &
       &-5.1651, -5.1651, -6.5129, -5.0000, -6.4818,&
       &-5.2223, -5.2223, -6.4818, -5.2148, -12.430,&
       &-5.0000, -5.0000, -6.3260, -6.5405, -6.5405,&
       &-13.5760, -5.1651, -6.5405]


  !  RESIDUAL ERROR ESTIMATES WERE MULTIPLIED BY 0.75 TO APPROXIMATE
  !  CORRECTION FOR MEASUREMENT ERROR.

  real, parameter :: BLKDAT_SIGMAR_TT(MAXSP_TT) = [real :: &
       &0.46710, 0.46710, 0.48664,     0.2, 0.47645,&
       &0.48657, 0.48657, 0.47645, 0.44065,   0.230,&
       &0.2,     0.2,  0.5107,  0.3750,     0.2,&
       &0.5357, 0.46710,      0.2]

  real, parameter :: BLKDAT_BREAK_TT(MAXSP_TT) = [real :: &
       &3.,   3.,   3.,  99.,   3.,   3.,   3.,   3.,   3.,   3.,&
       &99.,  99.,  99.,   3.,   1.,  99.,   3.,  1.]


  ! DATA STATEMENTS FOR VARIABLES IN VARCOM COMMON BLOCK

  real, parameter :: BLKDAT_B0ACCF_TT(MAXSP_TT) = [real :: &
       &1.17527,  1.17527, -4.35709,       0., -0.55052,&
       &0., -0.90086, -0.55052, -4.35709,       0.,&
       &0.,       0.,       0.,       0.,       0.,&
       &0.,  1.17527,       0.]

  real, parameter :: BLKDAT_B1ACCF_TT(MAXSP_TT) = [real :: &
       &-0.42124, -0.42124,  0.67307,       0., -0.02858,&
       &0.,  0.16996, -0.02858,  0.67307,       0.,&
       &0.,       0.,       0.,       0.,       0.,&
       &0., -0.42124,       0.]

  real, parameter :: BLKDAT_B0BCCF_TT(MAXSP_TT) = [real :: &
       &-2.56002, -2.56002, -2.49682,       0., -2.26007,&
       &0., -1.50963, -2.26007, -2.49682,       0.,&
       &0.,       0.,       0.,       0.,       0.,&
       &0., -2.56002,       0.]

  real, parameter :: BLKDAT_B1BCCF_TT(MAXSP_TT) = [real :: &
       &-0.58642, -0.58642, -0.51938,       0., -0.67115,&
       &0., -0.61825, -0.67115, -0.51938,       0.,&
       &0.,       0.,       0.,       0.,       0.,&
       &0., -0.58642,       0.]

  real, parameter :: BLKDAT_B0ASTD_TT(MAXSP_TT) = [real :: &
       &1.08720,  1.08720,  1.13785,       0.,  1.09730,&
       &0.,  1.00749,  1.09730,  1.13785,       0.,&
       &0.,       0.,       0.,       0.,       0.,&
       &0.,  1.08720,       0.]

  real, parameter :: BLKDAT_B1BSTD_TT(MAXSP_TT) = [real :: &
       &-0.00230, -0.00230, -0.00185,       0., -0.00130,&
       &0., -0.00435, -0.00130, -0.00185,       0.,&
       &0.,       0.,       0.,       0.,       0.,&
       &0., -0.00230,       0.]

  ! UT: native initialization tables.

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

  real, parameter :: BLKDAT_COR2_UT(MAXSP) = [real :: &
       &spread(1.,1,(MAXSP))]

  real, parameter :: BLKDAT_HCOR2_UT(MAXSP) = [real :: &
       &spread(1.,1,(MAXSP))]

  real, parameter :: BLKDAT_RCOR2_UT(MAXSP) = [real :: &
       &spread(1.0,1,(MAXSP))]

  real, parameter :: BLKDAT_BKRAT_UT(MAXSP) = [real :: &
       &spread(0.,1,(MAXSP))]


  ! COMMON STATEMENT FOR ESCOMN VARIABLE

  real, parameter :: BLKDAT_XMIN_UT(MAXSP_UT) = [real :: &
       &1.0, 1.0, 1.0, 0.5, 0.5, 6.0, 1.0, 0.5, 0.5, 1.0,&
       &0.5, 0.5, 0.5, 0.5, 0.5, 0.5, 0.5, 3.0, 3.0, 0.5,&
       &0.5, 3.0, 0.5, 0.5]

  real, parameter :: BLKDAT_DBHMID_UT(NDBHCL) = [real :: &
       &1.0,3.0,5.0,7.0,9.0,12.0,16.0,20.0,24.0,28.0]

  integer, parameter :: BLKDAT_ISPSPE_UT(NSPSPE_UT) = [integer :: &
       &6,13,18,19,21,22]

  real, parameter :: BLKDAT_BNORML_UT(20) = [real :: &
       &spread(1.0,1,3),1.046,1.093,1.139,1.186,1.232,1.278,1.325,1.371,&
       &1.418,1.464,1.510,1.557,1.603,1.649,1.696,1.742,1.789]

  real, parameter :: BLKDAT_HHTMAX_UT(MAXSP_UT) = [real :: &
       &9.0, 9.0, 10.0, 7.0, 7.0, 16.0, 10.0, 7.0, 7.0, 10.0,&
       &6.0, 6.0, 10.0, 6.0, 6.0,  6.0,  9.0,16.0,16.0,  6.0,&
       &6.0,16.0,  9.0,10.0]

  integer, parameter :: BLKDAT_IFORCD_UT(MXFRCDS_UT) = [integer :: &
       &401,407,408,410,418,419,  0,  0,  0,  0,&
       &0,  0,  0,  0,  0,  0,  0,  0,  0,  0]

  integer, parameter :: BLKDAT_IFORST_UT(MXFRCDS_UT) = [integer :: &
       &spread(1,1,(MXFRCDS_UT))]


  !     OCURHT ZEROES OUT PROBABILITIES WHICH CANNOT OCCUR BY DEFINITION.
  !     (DIMENSIONED (16,MAXSP) WITH THE 16 BEING THE HABITAT TYPE GROUP
  !      AS SHOWN IN TABLE 3, PG 6, GTR INT-279) WHICH DOES NOT PERTAIN
  !      TO THE UT VARIANT)

  real, parameter :: BLKDAT_OCURHT_UT(16,24) = reshape([real :: &
       &spread(0.0,1,(16)*(24))], [16,24])


  !     OCURNF ZEROES OUT PROBABILITIES ON NATIONAL FORESTS BY SPECIES.
  !     (DIMENSIONED 20,MAXSP WITH THE 20 BEING 20 FOREST CODES SHOWN
  !      IN ARRAY IFORCD ABOVE AND MAPPED AS SHOWN IN ARRAY IFORST)

  real, parameter :: BLKDAT_OCURNF_UT(20,24) = reshape([real :: &
       &spread(0.0,1,(20)*(24))], [20,24])

  character(len=4), parameter :: BLKDAT_NSP_UT(MAXSP_UT,3) = reshape([character(len=4) :: &
       &'WB1','LM1','DF1','WF1','BS1','AS1','LP1','ES1','AF1',&
       &'PP1','PI1','WJ1','GO1','PM1','RM1','UJ1','GB1','NC1',&
       &'FC1','MC1','BI1','BE1','OS1','OH1',&
       &'WB2','LM2','DF2','WF2','BS2','AS2','LP2','ES2','AF2',&
       &'PP2','PI2','WJ2','GO2','PM2','RM2','UJ2','GB2','NC2',&
       &'FC2','MC2','BI2','BE2','OS2','OH2',&
       &'WB3','LM3','DF3','WF3','BS3','AS3','LP3','ES3','AF3',&
       &'PP3','PI3','WJ3','GO3','PM3','RM3','UJ3','GB3','NC3',&
       &'FC3','MC3','BI3','BE3','OS3','OH3'], [MAXSP_UT,3])

  integer, parameter :: BLKDAT_JTYPE_UT(122) = [integer :: &
       &spread(0,1,(122))]


  ! COMMON STATEMENT FOR COEFFS VARIABLES

  real, parameter :: BLKDAT_HT1_UT(MAXSP_UT) = [real :: &
       &4.1920,  4.1920,  4.5879,  4.3008,   4.5293,&
       &4.4421,  4.3767,  4.5293,  4.4717,   4.6024,&
       &3.2000,  3.2000,  3.2000,  3.2000,   3.2000,&
       &3.2000,  4.1920,  4.4421,  4.4421,   5.1520,&
       &4.7000,  4.4421,  4.2597,  3.2000]

  real, parameter :: BLKDAT_HT2_UT(MAXSP_UT) = [real :: &
       &-5.1651, -5.1651, -8.9277, -6.8139,  -7.7725,&
       &-6.5405, -6.1281, -7.7725, -6.7387, -11.4693,&
       &-5.0000, -5.0000, -5.0000, -5.0000,  -5.0000,&
       &-5.0000, -5.1651, -6.5405, -6.5405, -13.5760,&
       &-6.3260, -6.5405, -9.3949, -5.0000]


  !  RESIDUAL ERROR ESTIMATES WERE MULTIPLIED BY 0.75 TO APPROXIMATE
  !  CORRECTION FOR MEASUREMENT ERROR; 6/11/91--WRW.

  real, parameter :: BLKDAT_SIGMAR_UT(MAXSP_UT) = [real :: &
       &0.46710, 0.46710, 0.34418, 0.24060, 0.35168,&
       &0.37500, 0.28860, 0.35168, 0.28005, 0.27338,&
       &0.2,     0.2,     0.2,     0.2,     0.2,&
       &0.2,     0.2,     0.2,     0.2,  0.5357,&
       &0.5107,     0.2, 0.46710,     0.2]

  real, parameter :: BLKDAT_BREAK_UT(MAXSP_UT) = [real :: &
       &3.,   3.,   3.,   3.,   3.,   3.,   3.,   3.,   3.,   3.,&
       &99.,  99.,  99.,  99.,  99.,  99.,  99.,   1.,   1.,  99.,&
       &99.,   1.,   3.,  99.]

  ! WC: native initialization tables.

  ! TYPE DECLARATIONS AND COMMON STATEMENT FOR CONTROL VARIABLES.

  real, parameter :: BLKDAT_COR2_WC(MAXSP) = [real :: &
       &spread(1.,1,(MAXSP))]

  real, parameter :: BLKDAT_HCOR2_WC(MAXSP) = [real :: &
       &spread(1.,1,(MAXSP))]

  real, parameter :: BLKDAT_RCOR2_WC(MAXSP) = [real :: &
       &spread(1.0,1,(MAXSP))]

  real, parameter :: BLKDAT_BKRAT_WC(MAXSP) = [real :: &
       &spread(0.,1,(MAXSP))]


  ! COMMON STATEMENT FOR ESCOMN VARIABLE

  real, parameter :: BLKDAT_XMIN_WC(MAXSP_WC) = [real :: &
       &1.0, spread(1.5,1,2), spread(1.0,1,7), 1.4, spread(1.0,1,3), 1.3, 1.5,&
       &spread(1.0,1,13), 1.5, spread(1.0,1,9)]

  integer, parameter :: BLKDAT_ISPSPE_WC(NSPSPE_WC) = [integer :: &
       &17,21,22,23,24,25,26,27,28,33,34,35,36,37]

  real, parameter :: BLKDAT_HHTMAX_WC(MAXSP_WC) = [real :: &
       &spread(20.0,1,21),50.0,spread(20.0,1,17)]

  real, parameter :: BLKDAT_DBHMID_WC(NDBHCL) = [real :: &
       &1.0,3.0,5.0,7.0,9.0,12.0,16.0,20.0,24.0,28.0]

  real, parameter :: BLKDAT_BNORML_WC(20) = [real :: &
       &spread(1.0,1,3),1.046,1.093,1.139,1.186,1.232,1.278,1.325,1.371,&
       &1.418,1.464,1.510,1.557,1.603,1.649,1.696,1.742,1.789]

  integer, parameter :: BLKDAT_IFORCD_WC(MXFRCDS_WC) = [integer :: &
       &0,  0,  0,  0,  0,  0,  0,  0,  0,  0,&
       &0,  0,  0,  0,  0,  0,  0,  0,  0,  0]

  integer, parameter :: BLKDAT_IFORST_WC(MXFRCDS_WC) = [integer :: &
       &0,  0,  0,  0,  0,  0,  0,  0,  0,  0,&
       &0,  0,  0,  0,  0,  0,  0,  0,  0,  0]


  !     OCURHT ZEROES OUT PROBABILITIES WHICH CANNOT OCCUR BY DEFINITION.

  real, parameter :: BLKDAT_OCURHT_WC(16,MAXSP_WC) = reshape([real :: &
       &spread(0.0,1,(16)*(MAXSP_WC))], [16,MAXSP_WC])


  !     OCURNF ZEROES OUT PROBABILITIES ON NATIONAL FORESTS BY SPECIES.

  real, parameter :: BLKDAT_OCURNF_WC(20,MAXSP_WC) = reshape([real :: &
       &spread(0.0,1,(20)*(MAXSP_WC))], [20,MAXSP_WC])

  integer, parameter :: BLKDAT_JTYPE_WC(122) = [integer :: &
       &130,170,250,260,280,290,310,320,330,420,&
       &470,510,520,530,540,550,570,610,620,640,&
       &660,670,680,690,710,720,730,830,850,999,spread(0,1,92)]

  character(len=4), parameter :: BLKDAT_NSP_WC(MAXSP_WC,3) = reshape([character(len=4) :: &
       &'SF1','WF1','GF1','AF1','RF1','__1','NF1','YC1',&
       &'IC1','ES1','LP1','JP1','SP1','WP1','PP1','DF1','RW1','RC1',&
       &'WH1','MH1','BM1','RA1','WA1','PB1','GC1','AS1','CW1','WO1','WJ1',&
       &'LL1','WB1','KP1','PY1','DG1','HT1','CH1','WI1','__1','OT1',&
       &'SF2','WF2','GF2','AF2','RF2','__2','NF2','YC2',&
       &'IC2','ES2','LP2','JP2','SP2','WP2','PP2','DF2','RW2','RC2',&
       &'WH2','MH2','BM2','RA2','WA2','PB2','GC2','AS2','CW2','WO2','WJ2',&
       &'LL2','WB2','KP2','PY2','DG2','HT2','CH2','WI2','__2','OT2',&
       &'SF3','WF3','GF3','AF3','RF3','__3','NF3','YC3',&
       &'IC3','ES3','LP3','JP3','SP3','WP3','PP3','DF3','RW3','RC3',&
       &'WH3','MH3','BM3','RA3','WA3','PB3','GC3','AS3','CW3','WO3','WJ3',&
       &'LL3','WB3','KP3','PY3','DG3','HT3','CH3','WI3','__3','OT3'], [MAXSP_WC,3])


  ! COMMON STATEMENT FOR COEFFS VARIABLES

  !   HT1 AND HT2 ARE HEIGHT DUBBING COEFFICIENTS FOR TREES 5.0" DBH
  !   AND LARGER.

  real, parameter :: BLKDAT_HT1_WC(MAXSP_WC) = [real :: &
       &5.288, spread(5.308,1,2), spread(5.313,1,3), 5.327, 5.143, spread(5.188,1,2), 4.865, 5.333,&
       &spread(5.382,1,2), 5.333, 5.288, 5.3401, 5.271, 5.298, 5.081, 4.700,&
       &4.886, spread(5.152,1,7), spread(5.188,1,4), spread(5.152,1,6)]

  real, parameter :: BLKDAT_HT2_WC(MAXSP_WC) = [real :: &
       &-14.147, spread(-13.624,1,2), spread(-15.321,1,3), -15.450, -13.497, spread(-13.801,1,2),&
       &-9.305, -17.762, spread(-15.866,1,2), -17.762, -14.147, -15.9354, -14.996,&
       &-13.240, -13.430, -6.326, -8.792, spread(-13.576,1,7), spread(-13.801,1,4),&
       &spread(-13.576,1,6)]


  !  SIGMAR VALUES FOR
  !  **REFIT OF WO(28) by GOULD&HARRINGTON ESM 041910

  real, parameter :: BLKDAT_SIGMAR_WC(MAXSP_WC) = [real :: &
       &0.5450, spread(0.4390,1,2), 0.3960, spread(0.3102,1,2), 0.4275, 0.3931,&
       &spread(0.4842,1,2), 0.3690, 0.3222, spread(0.5494,1,2), 0.3222, 0.4456,&
       &0.6178, 0.4442, 0.4104, 0.3751, 0.5107, 0.7487,&
       &spread(0.5357,1,5), 0.236, 0.5357, spread(0.4842,1,4), spread(0.5357,1,6)]


  !   DATA STATEMENTS FOR VARIABLES IN VARCOM COMMON BLOCK.
  !   HTT1 IS USED TO STORE THE HEIGHT DUBBING COEFFICIENTS FOR TREES
  !   LESS THAN 5.0" DBH.

  real, parameter :: BLKDAT_HTT1_WC(MAXSP_WC,9) = reshape([real :: &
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

       &spread(0.0,1,156)], [MAXSP_WC,9])

  ! WS: native initialization tables.

  !     SPECIES LIST FOR WESTERN SIERRAS VARIANT.

  !     1 = SUGAR PINE (SP)                   PINUS LAMBERTIANA
  !     2 = DOUGLAS-FIR (DF)                  PSEUDOTSUGA MENZIESII
  !     3 = WHITE FIR (WF)                    ABIES CONCOLOR
  !     4 = GIANT SEQUOIA (GS)                SEQUOIADENDRON GIGANTEAUM
  !     5 = INCENSE CEDAR (IC)                CALOCEDRUS DECURRENS
  !     6 = JEFFREY PINE (JP)                 PINUS JEFFREYI
  !     7 = CALIFORNIA RED FIR (RF)           ABIES MAGNIFICA
  !     8 = PONDEROSA PINE (PP)               PINUS PONDEROSA
  !     9 = LODGEPOLE PINE (LP)               PINUS CONTORTA
  !    10 = WHITEBARK PINE (WB)               PINUS ALBICAULIS
  !    11 = WESTERN WHITE PINE (WP)           PINUS MONTICOLA
  !    12 = SINGLELEAF PINYON (PM)            PINUS MONOPHYLLA
  !    13 = PACIFIC SILVER FIR (SF)           ABIES AMABILIS
  !    14 = KNOBCONE PINE (KP)                PINUS ATTENUATA
  !    15 = FOXTAIL PINE (FP)                 PINUS BALFOURIANA
  !    16 = COULTER PINE (CP)                 PINUS COULTERI
  !    17 = LIMBER PINE (LM)                  PINUS FLEXILIS
  !    18 = MONTEREY PINE (MP)                PINUS RADIATA
  !    19 = CALIFORNIA FOOTHILL PINE (GP)     PINUS SABINIANA
  !    20 = WASHOE PINE (WE)                  PINUS WASHOENSIS
  !    21 = GREAT BASIN BRISTLECONE PINE (GB) PINUS LONGAEVA
  !    22 = BIGCONE DOUGLAS-FIR (BD)          PSEUDOTSUGA MACROCARPA
  !    23 = REDWOOD (RW)                      SEQUOIA SEMPERVIRENS
  !    24 = MOUNTAIN HEMLOCK (MH)             TSUGA MERTENSIANA
  !    25 = WESTERN JUNIPER (WJ)              JUNIPERUS OCIDENTALIS
  !    26 = UTAH JUNIPER (UJ)                 JUNIPERUS OSTEOSPERMA
  !    27 = CALIFORNIA JUNIPER (CJ)           JUNIPERUS CALIFORNICA
  !    28 = CALIFORNIA LIVE OAK (LO)          QUERCUS AGRIFOLIA
  !    29 = CANYON LIVE OAK (CY)              QUERCUS CHRYSOLEPSIS
  !    30 = BLUE OAK (BL)                     QUERCUS DOUGLASII
  !    31 = CALIFORNIA BLACK OAK (BO)         QUERQUS KELLOGGII
  !    32 = VALLEY OAK (VO)                   QUERCUS LOBATA
  !    33 = INTERIOR LIVE OAK (IO)            QUERCUS WISLIZENI
  !    34 = TANOAK (TO)                       LITHOCARPUS DENSIFLORUS
  !    35 = GIANT CHINQUAPIN (GC)             CHRYSOLEPIS CHRYSOPHYLLA
  !                                           VAR. CHRYSOPHYLLA
  !    36 = QUAKING ASPEN (AS)                POPULUS TREMULOIDES
  !    37 = CALIFORNIA-LAUREL (CL)            UMBELLULARIA CALIFORNICA
  !    38 = PACIFIC MADRONE (MA)              ARBUTUS MENZIESII
  !    39 = PACIFIC DOGWOOD (DG)              CORNUS NUTTALLII
  !    40 = BIGLEAF MAPLE (BM)                ACER MACROPHYLLUM
  !    41 = CURL-LEAF MOUNTAIN MAHOGANY (MC)  CERCOCARPUS LEDIFOLIUS
  !    42 = OTHER SOFTWOOD (OS)
  !    43 = OTHER HARDWOOD (OH)

  !  SURROGATE EQUATION ASSIGNMENT:

  !    FROM EXISTING WS EQUATIONS --
  !      USE 1(SP) FOR 11(WP) AND 24(MH)
  !      USE 2(DF) FOR 22(BD)
  !      USE 3(WF) FOR 13(SF)
  !      USE 4(GS) FOR 23(RW)
  !      USE 8(PP) FOR 18(MP)
  !      USE 34(TO) FOR 35(GC), 36(AS), 37(CL), 38(MA), AND 39(DG)
  !      USE 31(BO) FOR 28(LO), 29(CY), 30(BL), 32(VO), 33(IO), 40(BM), AND
  !                     43(OH)

  !    FROM CA VARIANT --
  !      USE CA11(KP) FOR 12(PM), 14(KP), 15(FP), 16(CP), 17(LM), 19(GP), 20(WE),
  !                       25(WJ), 26(WJ), AND 27(CJ)
  !      USE CA12(LP) FOR 9(LP) AND 10(WB)

  !    FROM SO VARIANT --
  !      USE SO30(MC) FOR 41(MC)

  !    FROM UT VARIANT --
  !      USE UT17(GB) FOR 21(GB)

  ! TYPE DECLARATIONS AND COMMON STATEMENT FOR CONTROL VARIABLES.

  real, parameter :: BLKDAT_BKRAT_WS(MAXSP) = [real :: &
       &spread(0.,1,(MAXSP))]

  real, parameter :: BLKDAT_COR2_WS(MAXSP) = [real :: &
       &spread(1.,1,(MAXSP))]

  real, parameter :: BLKDAT_HCOR2_WS(MAXSP) = [real :: &
       &spread(1.,1,(MAXSP))]

  real, parameter :: BLKDAT_RCOR2_WS(MAXSP) = [real :: &
       &spread(1.0,1,(MAXSP))]


  ! COMMON STATEMENT FOR ESCOMN VARIABLES

  real, parameter :: BLKDAT_XMIN_WS(MAXSP_WS) = [real :: &
       &2.0, 2.0, 2.0, 2.0, 2.0, 2.0, 2.0, 2.0, 1.0, 1.0,&
       &2.0, 1.0, 2.0, 1.0, 1.0, 1.0, 1.0, 2.0, 1.0, 1.0,&
       &0.5, 2.0, 2.0, 2.0, 1.0, 1.0, 1.0, 2.0, 2.0, 2.0,&
       &2.0, 2.0, 2.0, 2.0, 2.0, 2.0, 2.0, 2.0, 2.0, 2.0,&
       &1.0, 2.0, 2.0]

  real, parameter :: BLKDAT_DBHMID_WS(NDBHCL) = [real :: &
       &1.0,3.0,5.0,7.0,9.0,12.0,16.0,20.0,24.0,28.0]

  integer, parameter :: BLKDAT_ISPSPE_WS(NSPSPE_WS) = [integer :: &
       &23,28,29,30,31,32,33,34,35,36,37,38,39,40]

  real, parameter :: BLKDAT_BNORML_WS(20) = [real :: &
       &spread(1.0,1,3),1.046,1.093,1.139,1.186,1.232,1.278,1.325,&
       &1.371,1.418,1.464,1.510,1.557,1.603,1.649,1.696,1.742,1.789]

  real, parameter :: BLKDAT_HHTMAX_WS(MAXSP_WS) = [real :: &
       &27.0, 21.0, 21.0, 22.0, 20.0, 18.0, 18.0, 17.0, 20.0, 20.0,&
       &27.0, 20.0, 21.0, 20.0, 20.0, 20.0, 20.0, 17.0, 20.0, 20.0,&
       &9.0, 21.0, 22.0, 27.0, 20.0, 20.0, 20.0, 24.0, 24.0, 24.0,&
       &24.0, 24.0, 24.0, 22.0, 22.0, 22.0, 22.0, 22.0, 22.0, 24.0,&
       &20.0, 23.0, 24.0]

  integer, parameter :: BLKDAT_IFORCD_WS(MXFRCDS_WS) = [integer :: &
       &103,104,105,106,621,110,113,114,116,117,&
       &118,109,111,112,412,402,108,102,115,  0]

  integer, parameter :: BLKDAT_IFORST_WS(MXFRCDS_WS) = [integer :: &
       &3,  4,  5,  4,  7, 10,  4, 14, 16, 17,&
       &4,  9, 11, 12, 19, 20, 11,  9, 12,  4]


  !     OCURHT ZEROES OUT PROBABILITIES WHICH CANNOT OCCUR BY DEFINITION.
  !     (DIMENSIONED (16,MAXSP) WITH THE 16 BEING THE HABITAT TYPE GROUP
  !      AS SHOWN IN TABLE 3, PG 6, GTR INT-279) WHICH DOES NOT PERTAIN
  !      TO THE WS VARIANT)

  real, parameter :: BLKDAT_OCURHT_WS(16,MAXSP_WS) = reshape([real :: &
       &spread(0.0,1,(16)*(MAXSP_WS))], [16,MAXSP_WS])


  !     OCURNF ZEROES OUT PROBABILITIES ON NATIONAL FORESTS BY SPECIES.
  !     (DIMENSIONED 20,MAXSP WITH THE 20 BEING 20 FOREST CODES SHOWN
  !      IN ARRAY IFORCD ABOVE AND MAPPED AS SHOWN IN ARRAY IFORST)

  real, parameter :: BLKDAT_OCURNF_WS(20,MAXSP_WS) = reshape([real :: &
       &spread(0.0,1,(20)*(MAXSP_WS))], [20,MAXSP_WS])

  integer, parameter :: BLKDAT_JTYPE_WS(122) = [integer :: &
       &130,170,250,260,280,290,310,320,330,420,&
       &470,510,520,530,540,550,570,610,620,640,&
       &660,670,680,690,710,720,730,830,850,999,spread(0,1,92)]

  character(len=4), parameter :: BLKDAT_NSP_WS(MAXSP_WS,3) = reshape([character(len=4) :: &
       &'SP1','DF1','WF1','GS1','IC1','JP1','RF1','PP1','LP1','WB1',&
       &'WP1','PM1','SF1','KP1','FP1','CP1','LM1','MP1','GP1','WE1',&
       &'GB1','BD1','RW1','MH1','WJ1','UJ1','CJ1','LO1','CY1','BL1',&
       &'BO1','VO1','IO1','TO1','GC1','AS1','CL1','MA1','DG1','BM1',&
       &'MC1','OS1','OH1',&
       &'SP2','DF2','WF2','GS2','IC2','JP2','RF2','PP2','LP2','WB2',&
       &'WP2','PM2','SF2','KP2','FP2','CP2','LM2','MP2','GP2','WE2',&
       &'GB2','BD2','RW2','MH2','WJ2','UJ2','CJ2','LO2','CY2','BL2',&
       &'BO2','VO2','IO2','TO2','GC2','AS2','CL2','MA2','DG2','BM2',&
       &'MC2','OS2','OH2',&
       &'SP3','DF3','WF3','GS3','IC3','JP3','RF3','PP3','LP3','WB3',&
       &'WP3','PM3','SF3','KP3','FP3','CP3','LM3','MP3','GP3','WE3',&
       &'GB3','BD3','RW3','MH3','WJ3','UJ3','CJ3','LO3','CY3','BL3',&
       &'BO3','VO3','IO3','TO3','GC3','AS3','CL3','MA3','DG3','BM3',&
       &'MC3','OS3','OH3'], [MAXSP_WS,3])

  real, parameter :: BLKDAT_SIGMAR_WS(MAXSP_WS) = [real :: &
       &0.347,  0.407,  0.347, 0.6178,  0.433,&
       &0.289, 0.4182,  0.371, 0.4169, 0.4169,&
       &0.347, 0.4392,  0.347, 0.4392, 0.4392,&
       &0.4392, 0.4392,  0.371, 0.4392, 0.4392,&
       &0.2,  0.407, 0.6178,  0.347, 0.4392,&
       &0.4392, 0.4392, 0.4721, 0.4721, 0.4721,&
       &0.4721, 0.4721, 0.4721, 0.4744, 0.4744,&
       &0.4744, 0.4744, 0.4744, 0.4744, 0.4721,&
       &0.5357,  0.313, 0.4721]


  !   COMMON STATEMENT FOR COEFFS VARIABLES

  real, parameter :: BLKDAT_HT1_WS(MAXSP_WS) = [real :: &
       &4.86039, 4.86039, 4.86039, 5.3401, 4.86039,&
       &4.86039, 4.86039, 4.86039,  4.8358,  4.8358,&
       &4.86039,  4.6843, 4.86039,  4.6843,  4.6843,&
       &4.6843,  4.6843, 4.86039,  4.6843,  4.6843,&
       &4.1920, 4.86039, 5.3401, 4.86039,  4.6843,&
       &4.6843,  4.6843, 4.80420, 4.80420, 4.80420,&
       &4.80420, 4.80420, 4.80420, 4.80420, 4.80420,&
       &4.80420, 4.80420, 4.80420, 4.80420, 4.80420,&
       &5.1520, 4.86039, 4.80420]

  real, parameter :: BLKDAT_HT2_WS(MAXSP_WS) = [real :: &
       &-9.32795, -9.32795, -9.32795, -15.9354, -9.32795,&
       &-9.32795, -9.32795, -9.32795,  -9.2077,  -9.2077,&
       &-9.32795,  -6.5516, -9.32795,  -6.5516,  -6.5516,&
       &-6.5516,  -6.5516, -9.32795,  -6.5516,  -6.5516,&
       &-5.1651, -9.32795, -15.9354, -9.32795,  -6.5516,&
       &-6.5516,  -6.5516, -9.92422, -9.92422, -9.92422,&
       &-9.92422, -9.92422, -9.92422, -9.92422, -9.92422,&
       &-9.92422, -9.92422, -9.92422, -9.92422, -9.92422,&
       &-13.5760, -9.32795, -9.92422]

contains

  subroutine BLKDAT_FAMILY
    use VARCFG_MOD, only: CFG_VARIANTCD
    use DISPATCH_MOD, only: DISPATCH_UNBOUND
    implicit none

    select case (CFG_VARIANTCD)
    case ('AK')
       call LOAD_STAND_DEFAULTS(DEFAULTS_AK, BKRAT_TABLE=BLKDAT_BKRAT_AK, BNORML_TABLE=BLKDAT_BNORML_AK,&
       &COR2_TABLE=BLKDAT_COR2_AK, DBHMID_TABLE=BLKDAT_DBHMID_AK, FIAJSP_TABLE=FIA_AK,&
       &HCOR2_TABLE=BLKDAT_HCOR2_AK, HHTMAX_TABLE=BLKDAT_HHTMAX_AK, HT1_TABLE=BLKDAT_HT1_AK,&
       &HT2_TABLE=BLKDAT_HT2_AK, HTT1_TABLE=BLKDAT_HTT1_AK, HTT11_TABLE=BLKDAT_HTT11_AK,&
       &HTT12_TABLE=BLKDAT_HTT12_AK, HTT13_TABLE=BLKDAT_HTT13_AK, HTT2_TABLE=BLKDAT_HTT2_AK,&
       &IFORCD_TABLE=BLKDAT_IFORCD_AK, IFORST_TABLE=BLKDAT_IFORST_AK, ISPSPE_TABLE=BLKDAT_ISPSPE_AK,&
       &JSP_TABLE=ALPHA_AK, JTYPE_TABLE=BLKDAT_JTYPE_AK, NSP_TABLE=BLKDAT_NSP_AK,&
       &OCURFT_TABLE=BLKDAT_OCURFT_AK, OCURHT_TABLE=BLKDAT_OCURHT_AK, OCURNF_TABLE=BLKDAT_OCURNF_AK,&
       &PLNJSP_TABLE=PLANTS_AK, RCOR2_TABLE=BLKDAT_RCOR2_AK, SIGMAR_TABLE=BLKDAT_SIGMAR_AK,&
       &XMIN_TABLE=BLKDAT_XMIN_AK)
    case ('BC')
       call LOAD_STAND_DEFAULTS(DEFAULTS_BC, BKRAT_TABLE=BLKDAT_BKRAT_BC, BNORML_TABLE=BLKDAT_BNORML_BC,&
       &COR2_TABLE=BLKDAT_COR2_BC, DBHMID_TABLE=BLKDAT_DBHMID_BC, FIAJSP_TABLE=FIA_BC,&
       &HCOR2_TABLE=BLKDAT_HCOR2_BC, HHTMAX_TABLE=BLKDAT_HHTMAX_BC, HT1_TABLE=BLKDAT_HT1_BC,&
       &HT2_TABLE=BLKDAT_HT2_BC, IFORCD_TABLE=BLKDAT_IFORCD_BC, IFORST_TABLE=BLKDAT_IFORST_BC,&
       &ISPSPE_TABLE=BLKDAT_ISPSPE_BC, JSP_TABLE=ALPHA_BC, JTYPE_TABLE=BLKDAT_JTYPE_BC,&
       &NSP_TABLE=BLKDAT_NSP_BC, OCURHT_TABLE=BLKDAT_OCURHT_BC, OCURNF_TABLE=BLKDAT_OCURNF_BC,&
       &PLNJSP_TABLE=PLANTS_BC, RCOR2_TABLE=BLKDAT_RCOR2_BC, SIGMAR_TABLE=BLKDAT_SIGMAR_BC,&
       &XMIN_TABLE=BLKDAT_XMIN_BC)
    case ('BM')
       call LOAD_STAND_DEFAULTS(DEFAULTS_BM, BKRAT_TABLE=BLKDAT_BKRAT_BM, BNORML_TABLE=BLKDAT_BNORML_BM,&
       &COR2_TABLE=BLKDAT_COR2_BM, DBHMID_TABLE=BLKDAT_DBHMID_BM, FIAJSP_TABLE=FIA_BM,&
       &HCOR2_TABLE=BLKDAT_HCOR2_BM, HHTMAX_TABLE=BLKDAT_HHTMAX_BM, HT1_TABLE=BLKDAT_HT1_BM,&
       &HT2_TABLE=BLKDAT_HT2_BM, IFORCD_TABLE=BLKDAT_IFORCD_BM, IFORST_TABLE=BLKDAT_IFORST_BM,&
       &ISPSPE_TABLE=BLKDAT_ISPSPE_BM, JSP_TABLE=ALPHA_BM, JTYPE_TABLE=BLKDAT_JTYPE_BM,&
       &NSP_TABLE=BLKDAT_NSP_BM, OCURHT_TABLE=BLKDAT_OCURHT_BM, OCURNF_TABLE=BLKDAT_OCURNF_BM,&
       &PLNJSP_TABLE=PLANTS_BM, RCOR2_TABLE=BLKDAT_RCOR2_BM, SIGMAR_TABLE=BLKDAT_SIGMAR_BM,&
       &XMIN_TABLE=BLKDAT_XMIN_BM)
    case ('CA')
       call LOAD_STAND_DEFAULTS(DEFAULTS_CA, BKRAT_TABLE=BLKDAT_BKRAT_CA, BNORML_TABLE=BLKDAT_BNORML_CA,&
       &COR2_TABLE=BLKDAT_COR2_CA, DBHMID_TABLE=BLKDAT_DBHMID_CA, FIAJSP_TABLE=FIA_CA,&
       &HCOR2_TABLE=BLKDAT_HCOR2_CA, HHTMAX_TABLE=BLKDAT_HHTMAX_CA, HT1_TABLE=BLKDAT_HT1_CA,&
       &HT2_TABLE=BLKDAT_HT2_CA, HTT1_TABLE=BLKDAT_HTT1_CA, IFORCD_TABLE=BLKDAT_IFORCD_CA,&
       &IFORST_TABLE=BLKDAT_IFORST_CA, ISPSPE_TABLE=BLKDAT_ISPSPE_CA, JSP_TABLE=ALPHA_CA,&
       &JTYPE_TABLE=BLKDAT_JTYPE_CA, NSP_TABLE=BLKDAT_NSP_CA, OCURHT_TABLE=BLKDAT_OCURHT_CA,&
       &OCURNF_TABLE=BLKDAT_OCURNF_CA, PLNJSP_TABLE=PLANTS_CA, RCOR2_TABLE=BLKDAT_RCOR2_CA,&
       &SIGMAR_TABLE=BLKDAT_SIGMAR_CA, XMIN_TABLE=BLKDAT_XMIN_CA)
    case ('CI')
       call LOAD_STAND_DEFAULTS(DEFAULTS_CI, BKRAT_TABLE=BLKDAT_BKRAT_CI, BNORML_TABLE=BLKDAT_BNORML_CI,&
       &COR2_TABLE=BLKDAT_COR2_CI, DBHMID_TABLE=BLKDAT_DBHMID_CI, FIAJSP_TABLE=FIA_CI,&
       &HCOR2_TABLE=BLKDAT_HCOR2_CI, HHTMAX_TABLE=BLKDAT_HHTMAX_CI, HT1_TABLE=BLKDAT_HT1_CI,&
       &HT2_TABLE=BLKDAT_HT2_CI, ICITYP_TABLE=BLKDAT_ICITYP_CI, IFORCD_TABLE=BLKDAT_IFORCD_CI,&
       &IFORST_TABLE=BLKDAT_IFORST_CI, ISPSPE_TABLE=BLKDAT_ISPSPE_CI, JSP_TABLE=ALPHA_CI,&
       &JTYPE_TABLE=BLKDAT_JTYPE_CI, NSP_TABLE=BLKDAT_NSP_CI, OCURHT_TABLE=BLKDAT_OCURHT_CI,&
       &OCURNF_TABLE=BLKDAT_OCURNF_CI, PLNJSP_TABLE=PLANTS_CI, RCOR2_TABLE=BLKDAT_RCOR2_CI,&
       &SIGMAR_TABLE=BLKDAT_SIGMAR_CI, XMIN_TABLE=BLKDAT_XMIN_CI)
    case ('CS')
       call LOAD_STAND_DEFAULTS(DEFAULTS_CS, BKRAT_TABLE=BLKDAT_BKRAT_CS, BNORML_TABLE=BLKDAT_BNORML_CS,&
       &COR2_TABLE=BLKDAT_COR2_CS, DBHMID_TABLE=BLKDAT_DBHMID_CS, FIAJSP_TABLE=FIA_CS,&
       &HCOR2_TABLE=BLKDAT_HCOR2_CS, HHTMAX_TABLE=BLKDAT_HHTMAX_CS, HT1_TABLE=BLKDAT_HT1_CS,&
       &HT2_TABLE=BLKDAT_HT2_CS, IFORCD_TABLE=BLKDAT_IFORCD_CS, IFORST_TABLE=BLKDAT_IFORST_CS,&
       &ISPSPE_TABLE=BLKDAT_ISPSPE_CS, JSP_TABLE=ALPHA_CS, JTYPE_TABLE=BLKDAT_JTYPE_CS,&
       &NSP_TABLE=BLKDAT_NSP_CS, OCURHT_TABLE=BLKDAT_OCURHT_CS, OCURNF_TABLE=BLKDAT_OCURNF_CS,&
       &PLNJSP_TABLE=PLANTS_CS, RCOR2_TABLE=BLKDAT_RCOR2_CS, SIGMAR_TABLE=BLKDAT_SIGMAR_CS,&
       &XMIN_TABLE=BLKDAT_XMIN_CS)
    case ('EC')
       call LOAD_STAND_DEFAULTS(DEFAULTS_EC, BKRAT_TABLE=BLKDAT_BKRAT_EC, BNORML_TABLE=BLKDAT_BNORML_EC,&
       &COR2_TABLE=BLKDAT_COR2_EC, DBHMID_TABLE=BLKDAT_DBHMID_EC, FIAJSP_TABLE=FIA_EC,&
       &HCOR2_TABLE=BLKDAT_HCOR2_EC, HHTMAX_TABLE=BLKDAT_HHTMAX_EC, HT1_TABLE=BLKDAT_HT1_EC,&
       &HT2_TABLE=BLKDAT_HT2_EC, HTT1_TABLE=BLKDAT_HTT1_EC, IFORCD_TABLE=BLKDAT_IFORCD_EC,&
       &IFORST_TABLE=BLKDAT_IFORST_EC, ISPSPE_TABLE=BLKDAT_ISPSPE_EC, JSP_TABLE=ALPHA_EC,&
       &JTYPE_TABLE=BLKDAT_JTYPE_EC, NSP_TABLE=BLKDAT_NSP_EC, OCURHT_TABLE=BLKDAT_OCURHT_EC,&
       &OCURNF_TABLE=BLKDAT_OCURNF_EC, PLNJSP_TABLE=PLANTS_EC, RCOR2_TABLE=BLKDAT_RCOR2_EC,&
       &SIGMAR_TABLE=BLKDAT_SIGMAR_EC, XMIN_TABLE=BLKDAT_XMIN_EC)
    case ('EM')
       call LOAD_STAND_DEFAULTS(DEFAULTS_EM, B0ACCF_TABLE=BLKDAT_B0ACCF_EM, B0ASTD_TABLE=BLKDAT_B0ASTD_EM,&
       &B0BCCF_TABLE=BLKDAT_B0BCCF_EM, B1ACCF_TABLE=BLKDAT_B1ACCF_EM, B1BCCF_TABLE=BLKDAT_B1BCCF_EM,&
       &B1BSTD_TABLE=BLKDAT_B1BSTD_EM, BKRAT_TABLE=BLKDAT_BKRAT_EM, BNORML_TABLE=BLKDAT_BNORML_EM,&
       &COR2_TABLE=BLKDAT_COR2_EM, DBHMID_TABLE=BLKDAT_DBHMID_EM, FIAJSP_TABLE=FIA_EM,&
       &HCOR2_TABLE=BLKDAT_HCOR2_EM, HHTMAX_TABLE=BLKDAT_HHTMAX_EM, HT1_TABLE=BLKDAT_HT1_EM,&
       &HT2_TABLE=BLKDAT_HT2_EM, IFORCD_TABLE=BLKDAT_IFORCD_EM, IFORST_TABLE=BLKDAT_IFORST_EM,&
       &ISPSPE_TABLE=BLKDAT_ISPSPE_EM, JSP_TABLE=ALPHA_EM, JTYPE_TABLE=BLKDAT_JTYPE_EM,&
       &NSP_TABLE=BLKDAT_NSP_EM, OCURHT_TABLE=BLKDAT_OCURHT_EM, OCURNF_TABLE=BLKDAT_OCURNF_EM,&
       &PLNJSP_TABLE=PLANTS_EM, RCOR2_TABLE=BLKDAT_RCOR2_EM, SIGMAR_TABLE=BLKDAT_SIGMAR_EM,&
       &XMIN_TABLE=BLKDAT_XMIN_EM)
    case ('IE')
       call LOAD_STAND_DEFAULTS(DEFAULTS_IE, BKRAT_TABLE=BLKDAT_BKRAT_IE, BNORML_TABLE=BLKDAT_BNORML_IE,&
       &COR2_TABLE=BLKDAT_COR2_IE, DBHMID_TABLE=BLKDAT_DBHMID_IE, FIAJSP_TABLE=FIA_IE,&
       &HCOR2_TABLE=BLKDAT_HCOR2_IE, HHTMAX_TABLE=BLKDAT_HHTMAX_IE, HT1_TABLE=BLKDAT_HT1_IE,&
       &HT2_TABLE=BLKDAT_HT2_IE, IFORCD_TABLE=BLKDAT_IFORCD_IE, IFORST_TABLE=BLKDAT_IFORST_IE,&
       &ISPSPE_TABLE=BLKDAT_ISPSPE_IE, JSP_TABLE=ALPHA_IE, JTYPE_TABLE=BLKDAT_JTYPE_IE,&
       &NSP_TABLE=BLKDAT_NSP_IE, OCURHT_TABLE=BLKDAT_OCURHT_IE, OCURNF_TABLE=BLKDAT_OCURNF_IE,&
       &PLNJSP_TABLE=PLANTS_IE, RCOR2_TABLE=BLKDAT_RCOR2_IE, SIGMAR_TABLE=BLKDAT_SIGMAR_IE,&
       &XMIN_TABLE=BLKDAT_XMIN_IE)
    case ('KT')
       call LOAD_STAND_DEFAULTS(DEFAULTS_KT, BKRAT_TABLE=KT_BARK_RATIO, BNORML_TABLE=BLKDAT_BNORML_KT,&
       &COR2_TABLE=BLKDAT_COR2_KT, DBHMID_TABLE=BLKDAT_DBHMID_KT, FIAJSP_TABLE=FIA_KT,&
       &HCOR2_TABLE=BLKDAT_HCOR2_KT, HHTMAX_TABLE=BLKDAT_HHTMAX_KT, HT1_TABLE=BLKDAT_HT1_KT,&
       &HT2_TABLE=BLKDAT_HT2_KT, IFORCD_TABLE=BLKDAT_IFORCD_KT, IFORST_TABLE=BLKDAT_IFORST_KT,&
       &ISPSPE_TABLE=BLKDAT_ISPSPE_KT, JSP_TABLE=ALPHA_KT, JTYPE_TABLE=BLKDAT_JTYPE_KT,&
       &KOTHAB_TABLE=BLKDAT_KOTHAB_KT, NSP_TABLE=BLKDAT_NSP_KT, OCURHT_TABLE=BLKDAT_OCURHT_KT,&
       &OCURNF_TABLE=BLKDAT_OCURNF_KT, PLNJSP_TABLE=PLANTS_KT, RCOR2_TABLE=BLKDAT_RCOR2_KT,&
       &SIGMAR_TABLE=BLKDAT_SIGMAR_KT, XMIN_TABLE=BLKDAT_XMIN_KT)
    case ('LS')
       call LOAD_STAND_DEFAULTS(DEFAULTS_LS, BKRAT_TABLE=BLKDAT_BKRAT_LS, BNORML_TABLE=BLKDAT_BNORML_LS,&
       &COR2_TABLE=BLKDAT_COR2_LS, DBHMID_TABLE=BLKDAT_DBHMID_LS, FIAJSP_TABLE=FIA_LS,&
       &HCOR2_TABLE=BLKDAT_HCOR2_LS, HHTMAX_TABLE=BLKDAT_HHTMAX_LS, HT1_TABLE=BLKDAT_HT1_LS,&
       &HT2_TABLE=BLKDAT_HT2_LS, IFORCD_TABLE=BLKDAT_IFORCD_LS, IFORST_TABLE=BLKDAT_IFORST_LS,&
       &ISPSPE_TABLE=BLKDAT_ISPSPE_LS, JSP_TABLE=ALPHA_LS, JTYPE_TABLE=BLKDAT_JTYPE_LS,&
       &NSP_TABLE=BLKDAT_NSP_LS, OCURHT_TABLE=BLKDAT_OCURHT_LS, OCURNF_TABLE=BLKDAT_OCURNF_LS,&
       &PLNJSP_TABLE=PLANTS_LS, RCOR2_TABLE=BLKDAT_RCOR2_LS, SIGMAR_TABLE=BLKDAT_SIGMAR_LS,&
       &XMIN_TABLE=BLKDAT_XMIN_LS)
    case ('NC')
       call LOAD_STAND_DEFAULTS(DEFAULTS_NC, BKRAT_TABLE=BLKDAT_BKRAT_NC, BNORML_TABLE=BLKDAT_BNORML_NC,&
       &COR2_TABLE=BLKDAT_COR2_NC, DBHMID_TABLE=BLKDAT_DBHMID_NC, FIAJSP_TABLE=FIA_NC,&
       &HCOR2_TABLE=BLKDAT_HCOR2_NC, HHTMAX_TABLE=BLKDAT_HHTMAX_NC, HT1_TABLE=BLKDAT_HT1_NC,&
       &HT2_TABLE=BLKDAT_HT2_NC, IFORCD_TABLE=BLKDAT_IFORCD_NC, IFORST_TABLE=BLKDAT_IFORST_NC,&
       &ISPSPE_TABLE=BLKDAT_ISPSPE_NC, JSP_TABLE=ALPHA_NC, JTYPE_TABLE=BLKDAT_JTYPE_NC,&
       &NSP_TABLE=BLKDAT_NSP_NC, OCURHT_TABLE=BLKDAT_OCURHT_NC, OCURNF_TABLE=BLKDAT_OCURNF_NC,&
       &PLNJSP_TABLE=PLANTS_NC, RCOR2_TABLE=BLKDAT_RCOR2_NC, SIGMAR_TABLE=BLKDAT_SIGMAR_NC,&
       &XMIN_TABLE=BLKDAT_XMIN_NC)
    case ('NE')
       call LOAD_STAND_DEFAULTS(DEFAULTS_NE, BKRAT_TABLE=BLKDAT_BKRAT_NE, BNORML_TABLE=BLKDAT_BNORML_NE,&
       &COR2_TABLE=BLKDAT_COR2_NE, DBHMID_TABLE=BLKDAT_DBHMID_NE, FIAJSP_TABLE=FIA_NE,&
       &HCOR2_TABLE=BLKDAT_HCOR2_NE, HHTMAX_TABLE=BLKDAT_HHTMAX_NE, IFORCD_TABLE=BLKDAT_IFORCD_NE,&
       &IFORST_TABLE=BLKDAT_IFORST_NE, ISPSPE_TABLE=BLKDAT_ISPSPE_NE, JSP_TABLE=ALPHA_NE,&
       &JTYPE_TABLE=BLKDAT_JTYPE_NE, NSP_TABLE=BLKDAT_NSP_NE, OCURHT_TABLE=BLKDAT_OCURHT_NE,&
       &OCURNF_TABLE=BLKDAT_OCURNF_NE, PLNJSP_TABLE=PLANTS_NE, RCOR2_TABLE=BLKDAT_RCOR2_NE,&
       &SIGMAR_TABLE=BLKDAT_SIGMAR_NE, XMIN_TABLE=BLKDAT_XMIN_NE)
    case ('OC')
       call LOAD_STAND_DEFAULTS(DEFAULTS_OC, BKRAT_TABLE=BLKDAT_BKRAT_OC, BNORML_TABLE=BLKDAT_BNORML_OC,&
       &COR2_TABLE=BLKDAT_COR2_OC, DBHMID_TABLE=BLKDAT_DBHMID_OC, FIAJSP_TABLE=FIA_OC,&
       &HCOR2_TABLE=BLKDAT_HCOR2_OC, HHTMAX_TABLE=BLKDAT_HHTMAX_OC, HT1_TABLE=BLKDAT_HT1_OC,&
       &HT2_TABLE=BLKDAT_HT2_OC, HTT1_TABLE=BLKDAT_HTT1_OC, IFORCD_TABLE=BLKDAT_IFORCD_OC,&
       &IFORST_TABLE=BLKDAT_IFORST_OC, ISPSPE_TABLE=BLKDAT_ISPSPE_OC, JSP_TABLE=ALPHA_OC,&
       &JTYPE_TABLE=BLKDAT_JTYPE_OC, NSP_TABLE=BLKDAT_NSP_OC, OCURHT_TABLE=BLKDAT_OCURHT_OC,&
       &OCURNF_TABLE=BLKDAT_OCURNF_OC, PLNJSP_TABLE=PLANTS_OC, RCOR2_TABLE=BLKDAT_RCOR2_OC,&
       &SIGMAR_TABLE=BLKDAT_SIGMAR_OC, XMIN_TABLE=BLKDAT_XMIN_OC)
    case ('ON')
       call LOAD_STAND_DEFAULTS(DEFAULTS_ON, BKRAT_TABLE=BLKDAT_BKRAT_ON, BNORML_TABLE=BLKDAT_BNORML_ON,&
       &COR2_TABLE=BLKDAT_COR2_ON, DBHMID_TABLE=BLKDAT_DBHMID_ON, FIAJSP_TABLE=FIA_ON,&
       &HCOR2_TABLE=BLKDAT_HCOR2_ON, HHTMAX_TABLE=BLKDAT_HHTMAX_ON, HT1_TABLE=BLKDAT_HT1_ON,&
       &HT2_TABLE=BLKDAT_HT2_ON, IFORCD_TABLE=BLKDAT_IFORCD_ON, IFORST_TABLE=BLKDAT_IFORST_ON,&
       &ISPSPE_TABLE=BLKDAT_ISPSPE_ON, JSP_TABLE=ALPHA_ON, JTYPE_TABLE=BLKDAT_JTYPE_ON,&
       &NSP_TABLE=BLKDAT_NSP_ON, OCURHT_TABLE=BLKDAT_OCURHT_ON, OCURNF_TABLE=BLKDAT_OCURNF_ON,&
       &PLNJSP_TABLE=PLANTS_ON, RCOR2_TABLE=BLKDAT_RCOR2_ON, SIGMAR_TABLE=BLKDAT_SIGMAR_ON,&
       &XMIN_TABLE=BLKDAT_XMIN_ON)
    case ('OP')
       call LOAD_STAND_DEFAULTS(DEFAULTS_OP, BKRAT_TABLE=BLKDAT_BKRAT_OP, BNORML_TABLE=BLKDAT_BNORML_OP,&
       &COR2_TABLE=BLKDAT_COR2_OP, DBHMID_TABLE=BLKDAT_DBHMID_OP, FIAJSP_TABLE=FIA_OP,&
       &HCOR2_TABLE=BLKDAT_HCOR2_OP, HHTMAX_TABLE=BLKDAT_HHTMAX_OP, HT1_TABLE=BLKDAT_HT1_OP,&
       &HT2_TABLE=BLKDAT_HT2_OP, HTT1_TABLE=BLKDAT_HTT1_OP, IFORCD_TABLE=BLKDAT_IFORCD_OP,&
       &IFORST_TABLE=BLKDAT_IFORST_OP, ISPSPE_TABLE=BLKDAT_ISPSPE_OP, JSP_TABLE=ALPHA_OP,&
       &JTYPE_TABLE=BLKDAT_JTYPE_OP, NSP_TABLE=BLKDAT_NSP_OP, OCURHT_TABLE=BLKDAT_OCURHT_OP,&
       &OCURNF_TABLE=BLKDAT_OCURNF_OP, PLNJSP_TABLE=PLANTS_OP, RCOR2_TABLE=BLKDAT_RCOR2_OP,&
       &SIGMAR_TABLE=BLKDAT_SIGMAR_OP, XMIN_TABLE=BLKDAT_XMIN_OP)
    case ('PN')
       call LOAD_STAND_DEFAULTS(DEFAULTS_PN, BKRAT_TABLE=BLKDAT_BKRAT_PN, BNORML_TABLE=BLKDAT_BNORML_PN,&
       &COR2_TABLE=BLKDAT_COR2_PN, DBHMID_TABLE=BLKDAT_DBHMID_PN, FIAJSP_TABLE=FIA_PN,&
       &HCOR2_TABLE=BLKDAT_HCOR2_PN, HHTMAX_TABLE=BLKDAT_HHTMAX_PN, HT1_TABLE=BLKDAT_HT1_PN,&
       &HT2_TABLE=BLKDAT_HT2_PN, HTT1_TABLE=BLKDAT_HTT1_PN, IFORCD_TABLE=BLKDAT_IFORCD_PN,&
       &IFORST_TABLE=BLKDAT_IFORST_PN, ISPSPE_TABLE=BLKDAT_ISPSPE_PN, JSP_TABLE=ALPHA_PN,&
       &JTYPE_TABLE=BLKDAT_JTYPE_PN, NSP_TABLE=BLKDAT_NSP_PN, OCURHT_TABLE=BLKDAT_OCURHT_PN,&
       &OCURNF_TABLE=BLKDAT_OCURNF_PN, PLNJSP_TABLE=PLANTS_PN, RCOR2_TABLE=BLKDAT_RCOR2_PN,&
       &SIGMAR_TABLE=BLKDAT_SIGMAR_PN, XMIN_TABLE=BLKDAT_XMIN_PN)
    case ('SN')
       call LOAD_STAND_DEFAULTS(DEFAULTS_SN, BKRAT_TABLE=BLKDAT_BKRAT_SN, BNORML_TABLE=BLKDAT_BNORML_SN,&
       &COR2_TABLE=BLKDAT_COR2_SN, DBHMID_TABLE=BLKDAT_DBHMID_SN, FIAJSP_TABLE=FIA_SN,&
       &HCOR2_TABLE=BLKDAT_HCOR2_SN, HHTMAX_TABLE=BLKDAT_HHTMAX_SN, IFORCD_TABLE=BLKDAT_IFORCD_SN,&
       &IFORST_TABLE=BLKDAT_IFORST_SN, ISPSPE_TABLE=BLKDAT_ISPSPE_SN, JSP_TABLE=ALPHA_SN,&
       &JTYPE_TABLE=BLKDAT_JTYPE_SN, NSP_TABLE=BLKDAT_NSP_SN, OCURHT_TABLE=BLKDAT_OCURHT_SN,&
       &OCURNF_TABLE=BLKDAT_OCURNF_SN, PLNJSP_TABLE=PLANTS_SN, RCOR2_TABLE=BLKDAT_RCOR2_SN,&
       &SIGMAR_TABLE=BLKDAT_SIGMAR_SN, XMIN_TABLE=BLKDAT_XMIN_SN)
    case ('SO')
       call LOAD_STAND_DEFAULTS(DEFAULTS_SO, BKRAT_TABLE=BLKDAT_BKRAT_SO, BNORML_TABLE=BLKDAT_BNORML_SO,&
       &COR2_TABLE=BLKDAT_COR2_SO, DBHMID_TABLE=BLKDAT_DBHMID_SO, FIAJSP_TABLE=FIA_SO,&
       &HCOR2_TABLE=BLKDAT_HCOR2_SO, HHTMAX_TABLE=BLKDAT_HHTMAX_SO, HT1_TABLE=BLKDAT_HT1_SO,&
       &HT2_TABLE=BLKDAT_HT2_SO, HTT1_TABLE=BLKDAT_HTT1_SO, HTT2_TABLE=BLKDAT_HTT2_SO,&
       &IFORCD_TABLE=BLKDAT_IFORCD_SO, IFORST_TABLE=BLKDAT_IFORST_SO, ISPSPE_TABLE=BLKDAT_ISPSPE_SO,&
       &JSP_TABLE=ALPHA_SO, JTYPE_TABLE=BLKDAT_JTYPE_SO, NSP_TABLE=BLKDAT_NSP_SO,&
       &OCURHT_TABLE=BLKDAT_OCURHT_SO, OCURNF_TABLE=BLKDAT_OCURNF_SO, PLNJSP_TABLE=PLANTS_SO,&
       &RCOR2_TABLE=BLKDAT_RCOR2_SO, SIGMAR_TABLE=BLKDAT_SIGMAR_SO, XMIN_TABLE=BLKDAT_XMIN_SO)
    case ('TT')
       call LOAD_STAND_DEFAULTS(DEFAULTS_TT, B0ACCF_TABLE=BLKDAT_B0ACCF_TT, B0ASTD_TABLE=BLKDAT_B0ASTD_TT,&
       &B0BCCF_TABLE=BLKDAT_B0BCCF_TT, B1ACCF_TABLE=BLKDAT_B1ACCF_TT, B1BCCF_TABLE=BLKDAT_B1BCCF_TT,&
       &B1BSTD_TABLE=BLKDAT_B1BSTD_TT, BKRAT_TABLE=BLKDAT_BKRAT_TT, BNORML_TABLE=BLKDAT_BNORML_TT,&
       &BREAK_TABLE=BLKDAT_BREAK_TT, COR2_TABLE=BLKDAT_COR2_TT, DBHMID_TABLE=BLKDAT_DBHMID_TT,&
       &FIAJSP_TABLE=FIA_TT, HCOR2_TABLE=BLKDAT_HCOR2_TT, HHTMAX_TABLE=BLKDAT_HHTMAX_TT,&
       &HT1_TABLE=BLKDAT_HT1_TT, HT2_TABLE=BLKDAT_HT2_TT, IFORCD_TABLE=BLKDAT_IFORCD_TT,&
       &IFORST_TABLE=BLKDAT_IFORST_TT, ISPSPE_TABLE=BLKDAT_ISPSPE_TT, JSP_TABLE=ALPHA_TT,&
       &JTYPE_TABLE=BLKDAT_JTYPE_TT, NSP_TABLE=BLKDAT_NSP_TT, OCURHT_TABLE=BLKDAT_OCURHT_TT,&
       &OCURNF_TABLE=BLKDAT_OCURNF_TT, PLNJSP_TABLE=PLANTS_TT, RCOR2_TABLE=BLKDAT_RCOR2_TT,&
       &SIGMAR_TABLE=BLKDAT_SIGMAR_TT, XMIN_TABLE=BLKDAT_XMIN_TT)
    case ('UT')
       call LOAD_STAND_DEFAULTS(DEFAULTS_UT, BKRAT_TABLE=BLKDAT_BKRAT_UT, BNORML_TABLE=BLKDAT_BNORML_UT,&
       &BREAK_TABLE=BLKDAT_BREAK_UT, COR2_TABLE=BLKDAT_COR2_UT, DBHMID_TABLE=BLKDAT_DBHMID_UT,&
       &FIAJSP_TABLE=FIA_UT, HCOR2_TABLE=BLKDAT_HCOR2_UT, HHTMAX_TABLE=BLKDAT_HHTMAX_UT,&
       &HT1_TABLE=BLKDAT_HT1_UT, HT2_TABLE=BLKDAT_HT2_UT, IFORCD_TABLE=BLKDAT_IFORCD_UT,&
       &IFORST_TABLE=BLKDAT_IFORST_UT, ISPSPE_TABLE=BLKDAT_ISPSPE_UT, JSP_TABLE=ALPHA_UT,&
       &JTYPE_TABLE=BLKDAT_JTYPE_UT, NSP_TABLE=BLKDAT_NSP_UT, OCURHT_TABLE=BLKDAT_OCURHT_UT,&
       &OCURNF_TABLE=BLKDAT_OCURNF_UT, PLNJSP_TABLE=PLANTS_UT, RCOR2_TABLE=BLKDAT_RCOR2_UT,&
       &SIGMAR_TABLE=BLKDAT_SIGMAR_UT, XMIN_TABLE=BLKDAT_XMIN_UT)
    case ('WC')
       call LOAD_STAND_DEFAULTS(DEFAULTS_WC, BKRAT_TABLE=BLKDAT_BKRAT_WC, BNORML_TABLE=BLKDAT_BNORML_WC,&
       &COR2_TABLE=BLKDAT_COR2_WC, DBHMID_TABLE=BLKDAT_DBHMID_WC, FIAJSP_TABLE=FIA_WC,&
       &HCOR2_TABLE=BLKDAT_HCOR2_WC, HHTMAX_TABLE=BLKDAT_HHTMAX_WC, HT1_TABLE=BLKDAT_HT1_WC,&
       &HT2_TABLE=BLKDAT_HT2_WC, HTT1_TABLE=BLKDAT_HTT1_WC, IFORCD_TABLE=BLKDAT_IFORCD_WC,&
       &IFORST_TABLE=BLKDAT_IFORST_WC, ISPSPE_TABLE=BLKDAT_ISPSPE_WC, JSP_TABLE=ALPHA_WC,&
       &JTYPE_TABLE=BLKDAT_JTYPE_WC, NSP_TABLE=BLKDAT_NSP_WC, OCURHT_TABLE=BLKDAT_OCURHT_WC,&
       &OCURNF_TABLE=BLKDAT_OCURNF_WC, PLNJSP_TABLE=PLANTS_WC, RCOR2_TABLE=BLKDAT_RCOR2_WC,&
       &SIGMAR_TABLE=BLKDAT_SIGMAR_WC, XMIN_TABLE=BLKDAT_XMIN_WC)
    case ('WS')
       call LOAD_STAND_DEFAULTS(DEFAULTS_WS, BKRAT_TABLE=BLKDAT_BKRAT_WS, BNORML_TABLE=BLKDAT_BNORML_WS,&
       &COR2_TABLE=BLKDAT_COR2_WS, DBHMID_TABLE=BLKDAT_DBHMID_WS, FIAJSP_TABLE=FIA_WS,&
       &HCOR2_TABLE=BLKDAT_HCOR2_WS, HHTMAX_TABLE=BLKDAT_HHTMAX_WS, HT1_TABLE=BLKDAT_HT1_WS,&
       &HT2_TABLE=BLKDAT_HT2_WS, IFORCD_TABLE=BLKDAT_IFORCD_WS, IFORST_TABLE=BLKDAT_IFORST_WS,&
       &ISPSPE_TABLE=BLKDAT_ISPSPE_WS, JSP_TABLE=ALPHA_WS, JTYPE_TABLE=BLKDAT_JTYPE_WS,&
       &NSP_TABLE=BLKDAT_NSP_WS, OCURHT_TABLE=BLKDAT_OCURHT_WS, OCURNF_TABLE=BLKDAT_OCURNF_WS,&
       &PLNJSP_TABLE=PLANTS_WS, RCOR2_TABLE=BLKDAT_RCOR2_WS, SIGMAR_TABLE=BLKDAT_SIGMAR_WS,&
       &XMIN_TABLE=BLKDAT_XMIN_WS)
    case default
       call DISPATCH_UNBOUND('BLKDAT_FAMILY')
    end select
  end subroutine BLKDAT_FAMILY

  subroutine LOAD_STAND_DEFAULTS(SETTINGS, B0ACCF_TABLE, B0ASTD_TABLE, B0BCCF_TABLE, B1ACCF_TABLE,&
       &B1BCCF_TABLE, B1BSTD_TABLE, BKRAT_TABLE, BNORML_TABLE, BREAK_TABLE, COR2_TABLE, DBHMID_TABLE,&
       &FIAJSP_TABLE, HCOR2_TABLE, HHTMAX_TABLE, HT1_TABLE, HT2_TABLE, HTT1_TABLE, HTT11_TABLE, HTT12_TABLE,&
       &HTT13_TABLE, HTT2_TABLE, ICITYP_TABLE, IFORCD_TABLE, IFORST_TABLE, ISPSPE_TABLE, JSP_TABLE,&
       &JTYPE_TABLE, KOTHAB_TABLE, NSP_TABLE, OCURFT_TABLE, OCURHT_TABLE, OCURNF_TABLE, PLNJSP_TABLE,&
       &RCOR2_TABLE, SIGMAR_TABLE, XMIN_TABLE)
    implicit none

    type(BLKDAT_DEFAULTS), intent(in) :: SETTINGS
    real, intent(in), optional :: B0ACCF_TABLE(:)
    real, intent(in), optional :: B0ASTD_TABLE(:)
    real, intent(in), optional :: B0BCCF_TABLE(:)
    real, intent(in), optional :: B1ACCF_TABLE(:)
    real, intent(in), optional :: B1BCCF_TABLE(:)
    real, intent(in), optional :: B1BSTD_TABLE(:)
    real, intent(in) :: BKRAT_TABLE(:)
    real, intent(in) :: BNORML_TABLE(:)
    real, intent(in), optional :: BREAK_TABLE(:)
    real, intent(in) :: COR2_TABLE(:)
    real, intent(in) :: DBHMID_TABLE(:)
    character(len=*), intent(in) :: FIAJSP_TABLE(:)
    real, intent(in) :: HCOR2_TABLE(:)
    real, intent(in) :: HHTMAX_TABLE(:)
    real, intent(in), optional :: HT1_TABLE(:)
    real, intent(in), optional :: HT2_TABLE(:)
    real, intent(in), optional :: HTT1_TABLE(:,:)
    real, intent(in), optional :: HTT11_TABLE(:)
    real, intent(in), optional :: HTT12_TABLE(:)
    real, intent(in), optional :: HTT13_TABLE(:)
    real, intent(in), optional :: HTT2_TABLE(:,:)
    integer, intent(in), optional :: ICITYP_TABLE(:)
    integer, intent(in) :: IFORCD_TABLE(:)
    integer, intent(in) :: IFORST_TABLE(:)
    integer, intent(in) :: ISPSPE_TABLE(:)
    character(len=*), intent(in) :: JSP_TABLE(:)
    integer, intent(in) :: JTYPE_TABLE(:)
    integer, intent(in), optional :: KOTHAB_TABLE(:)
    character(len=*), intent(in) :: NSP_TABLE(:,:)
    real, intent(in), optional :: OCURFT_TABLE(:,:)
    real, intent(in) :: OCURHT_TABLE(:,:)
    real, intent(in) :: OCURNF_TABLE(:,:)
    character(len=*), intent(in) :: PLNJSP_TABLE(:)
    real, intent(in) :: RCOR2_TABLE(:)
    real, intent(in) :: SIGMAR_TABLE(:)
    real, intent(in) :: XMIN_TABLE(:)

    select case (SETTINGS%INITIAL_DEFAULTS)
    case (INPUT_FORMAT_FIRST)
       TREFMT = SETTINGS%TREFMT
    case (BARK_CORRECTIONS_FIRST)
       BKRAT(1:size(BKRAT_TABLE,1)) = BKRAT_TABLE
       COR2(1:size(COR2_TABLE,1)) = COR2_TABLE
       HCOR2(1:size(HCOR2_TABLE,1)) = HCOR2_TABLE
    case (BARK_AFTER_CORRECTIONS)
       COR2(1:size(COR2_TABLE,1)) = COR2_TABLE
       HCOR2(1:size(HCOR2_TABLE,1)) = HCOR2_TABLE
    case (ARCHIVE_FIRST)
       LV2HTCP = .true.
       BKRAT(1:size(BKRAT_TABLE,1)) = BKRAT_TABLE
       COR2(1:size(COR2_TABLE,1)) = COR2_TABLE
       HCOR2(1:size(HCOR2_TABLE,1)) = HCOR2_TABLE
    case (HABITAT_FIRST)
       KOTHAB(1:size(KOTHAB_TABLE,1)) = KOTHAB_TABLE
       BKRAT(1:size(BKRAT_TABLE,1)) = BKRAT_TABLE
       COR2(1:size(COR2_TABLE,1)) = COR2_TABLE
       HCOR2(1:size(HCOR2_TABLE,1)) = HCOR2_TABLE
    end select
    RCOR2(1:size(RCOR2_TABLE,1)) = RCOR2_TABLE
    select case (SETTINGS%FORMAT_AND_RECORDS)
    case (RECORDS_FIRST)
       ICCODE = 0
       IRECNT = 0
    case (FORMAT_AFTER_CORRECTIONS)
       TREFMT = SETTINGS%TREFMT
    case (FORMAT_AFTER_BARK)
       BKRAT(1:size(BKRAT_TABLE,1)) = BKRAT_TABLE
       TREFMT = SETTINGS%TREFMT
    end select
    YR = SETTINGS%YR
    if (SETTINGS%RESET_RECORDS_AFTER_CYCLE) then
       IRECNT = 0
       ICCODE = 0
    end if
    IREAD = 15
    ISTDAT = 2
    JOLIST = 3
    JOSTND = 16
    JOSUM = 4
    JOTREE = 8
    if (SETTINGS%SET_LATE_CORRECTIONS) then
       BKRAT(1:size(BKRAT_TABLE,1)) = BKRAT_TABLE
       COR2(1:size(COR2_TABLE,1)) = COR2_TABLE
       HCOR2(1:size(HCOR2_TABLE,1)) = HCOR2_TABLE
    end if

    XMIN(1:size(XMIN_TABLE,1)) = XMIN_TABLE
    select case (SETTINGS%HEIGHT_BEFORE_DBH)
    case (HEIGHT_FIRST)
       HHTMAX(1:size(HHTMAX_TABLE,1)) = HHTMAX_TABLE
    case (SPROUTS_BEFORE_HEIGHT)
       ISPSPE(1:size(ISPSPE_TABLE,1)) = ISPSPE_TABLE
       HHTMAX(1:size(HHTMAX_TABLE,1)) = HHTMAX_TABLE
    end select
    DBHMID(1:size(DBHMID_TABLE,1)) = DBHMID_TABLE
    select case (SETTINGS%NORMAL_AND_FORESTS)
    case (NORMAL_SPROUT_FORESTS)
       BNORML(1:size(BNORML_TABLE,1)) = BNORML_TABLE
       ISPSPE(1:size(ISPSPE_TABLE,1)) = ISPSPE_TABLE
       IFORCD(1:size(IFORCD_TABLE,1)) = IFORCD_TABLE
       IFORST(1:size(IFORST_TABLE,1)) = IFORST_TABLE
    case (SPROUT_NORMAL_HEIGHT_FORESTS)
       ISPSPE(1:size(ISPSPE_TABLE,1)) = ISPSPE_TABLE
       BNORML(1:size(BNORML_TABLE,1)) = BNORML_TABLE
       HHTMAX(1:size(HHTMAX_TABLE,1)) = HHTMAX_TABLE
       IFORCD(1:size(IFORCD_TABLE,1)) = IFORCD_TABLE
       IFORST(1:size(IFORST_TABLE,1)) = IFORST_TABLE
    case (NORMAL_FORESTS)
       BNORML(1:size(BNORML_TABLE,1)) = BNORML_TABLE
       IFORCD(1:size(IFORCD_TABLE,1)) = IFORCD_TABLE
       IFORST(1:size(IFORST_TABLE,1)) = IFORST_TABLE
    case (NORMAL_FORESTS_SPROUT)
       BNORML(1:size(BNORML_TABLE,1)) = BNORML_TABLE
       IFORST(1:size(IFORST_TABLE,1)) = IFORST_TABLE
       IFORCD(1:size(IFORCD_TABLE,1)) = IFORCD_TABLE
       ISPSPE(1:size(ISPSPE_TABLE,1)) = ISPSPE_TABLE
    end select

    OCURHT(1:size(OCURHT_TABLE,1),1:size(OCURHT_TABLE,2)) = OCURHT_TABLE
    OCURNF(1:size(OCURNF_TABLE,1),1:size(OCURNF_TABLE,2)) = OCURNF_TABLE
    if (SETTINGS%SET_FOREST_TYPE_REGEN) then
       OCURFT(1:size(OCURFT_TABLE,1),1:size(OCURFT_TABLE,2)) = OCURFT_TABLE
       REGNBK = SETTINGS%REGNBK
    end if

    JSP(1:size(JSP_TABLE,1)) = JSP_TABLE

    FIAJSP(1:size(FIAJSP_TABLE,1)) = FIAJSP_TABLE
    PLNJSP(1:size(PLNJSP_TABLE,1)) = PLNJSP_TABLE
    if (SETTINGS%SET_EARLY_SPECIES_NAMES) then
       NSP(1:size(NSP_TABLE,1),1:size(NSP_TABLE,2)) = NSP_TABLE
    end if
    JTYPE(1:size(JTYPE_TABLE,1)) = JTYPE_TABLE
    select case (SETTINGS%HEIGHT_AND_SITE)
    case (HEIGHT_AK)
       NSP(1:size(NSP_TABLE,1),1:size(NSP_TABLE,2)) = NSP_TABLE
       HT1(1:size(HT1_TABLE,1)) = HT1_TABLE
       HT2(1:size(HT2_TABLE,1)) = HT2_TABLE
       SIGMAR(1:size(SIGMAR_TABLE,1)) = SIGMAR_TABLE
       HTT1(1:size(HTT1_TABLE,1),1:size(HTT1_TABLE,2)) = HTT1_TABLE
       HTT2(1:size(HTT2_TABLE,1),1:size(HTT2_TABLE,2)) = HTT2_TABLE
       HTT11(1:size(HTT11_TABLE,1)) = HTT11_TABLE
       HTT12(1:size(HTT12_TABLE,1)) = HTT12_TABLE
       HTT13(1:size(HTT13_TABLE,1)) = HTT13_TABLE
    case (HEIGHT_BASE)
       NSP(1:size(NSP_TABLE,1),1:size(NSP_TABLE,2)) = NSP_TABLE
       HT1(1:size(HT1_TABLE,1)) = HT1_TABLE
       HT2(1:size(HT2_TABLE,1)) = HT2_TABLE
       SIGMAR(1:size(SIGMAR_TABLE,1)) = SIGMAR_TABLE
       REGNBK = SETTINGS%REGNBK
    case (HEIGHT_SITE_DUMMY)
       NSP(1:size(NSP_TABLE,1),1:size(NSP_TABLE,2)) = NSP_TABLE
       HT1(1:size(HT1_TABLE,1)) = HT1_TABLE
       HT2(1:size(HT2_TABLE,1)) = HT2_TABLE
       SIGMAR(1:size(SIGMAR_TABLE,1)) = SIGMAR_TABLE
       HTT1(1:size(HTT1_TABLE,1),1:size(HTT1_TABLE,2)) = HTT1_TABLE
       REGNBK = SETTINGS%REGNBK
    case (HEIGHT_EASTERN)
       NSP(1:size(NSP_TABLE,1),1:size(NSP_TABLE,2)) = NSP_TABLE
       SIGMAR(1:size(SIGMAR_TABLE,1)) = SIGMAR_TABLE
       HT1(1:size(HT1_TABLE,1)) = HT1_TABLE
       HT2(1:size(HT2_TABLE,1)) = HT2_TABLE
       REGNBK = SETTINGS%REGNBK
    case (HEIGHT_CI)
       NSP(1:size(NSP_TABLE,1),1:size(NSP_TABLE,2)) = NSP_TABLE
       ICITYP(1:size(ICITYP_TABLE,1)) = ICITYP_TABLE
       HT1(1:size(HT1_TABLE,1)) = HT1_TABLE
       HT2(1:size(HT2_TABLE,1)) = HT2_TABLE
       SIGMAR(1:size(SIGMAR_TABLE,1)) = SIGMAR_TABLE
       REGNBK = SETTINGS%REGNBK
    case (HEIGHT_EM)
       NSP(1:size(NSP_TABLE,1),1:size(NSP_TABLE,2)) = NSP_TABLE
       HT1(1:size(HT1_TABLE,1)) = HT1_TABLE
       HT2(1:size(HT2_TABLE,1)) = HT2_TABLE
       SIGMAR(1:size(SIGMAR_TABLE,1)) = SIGMAR_TABLE
       B0ACCF(1:size(B0ACCF_TABLE,1)) = B0ACCF_TABLE
       B1ACCF(1:size(B1ACCF_TABLE,1)) = B1ACCF_TABLE
       B0BCCF(1:size(B0BCCF_TABLE,1)) = B0BCCF_TABLE
       B1BCCF(1:size(B1BCCF_TABLE,1)) = B1BCCF_TABLE
       B0ASTD(1:size(B0ASTD_TABLE,1)) = B0ASTD_TABLE
       B1BSTD(1:size(B1BSTD_TABLE,1)) = B1BSTD_TABLE
       REGNBK = SETTINGS%REGNBK
    case (HEIGHT_RESIDUAL_ONLY)
       NSP(1:size(NSP_TABLE,1),1:size(NSP_TABLE,2)) = NSP_TABLE
       SIGMAR(1:size(SIGMAR_TABLE,1)) = SIGMAR_TABLE
       REGNBK = SETTINGS%REGNBK
    case (HEIGHT_SO)
       NSP(1:size(NSP_TABLE,1),1:size(NSP_TABLE,2)) = NSP_TABLE
       SIGMAR(1:size(SIGMAR_TABLE,1)) = SIGMAR_TABLE
       HT1(1:size(HT1_TABLE,1)) = HT1_TABLE
       HT2(1:size(HT2_TABLE,1)) = HT2_TABLE
       HTT1(1:size(HTT1_TABLE,1),1:size(HTT1_TABLE,2)) = HTT1_TABLE
       HTT2(1:size(HTT2_TABLE,1),1:size(HTT2_TABLE,2)) = HTT2_TABLE
       REGNBK = SETTINGS%REGNBK
    case (HEIGHT_TT)
       NSP(1:size(NSP_TABLE,1),1:size(NSP_TABLE,2)) = NSP_TABLE
       HT1(1:size(HT1_TABLE,1)) = HT1_TABLE
       HT2(1:size(HT2_TABLE,1)) = HT2_TABLE
       SIGMAR(1:size(SIGMAR_TABLE,1)) = SIGMAR_TABLE
       BREAK(1:size(BREAK_TABLE,1)) = BREAK_TABLE
       B0ACCF(1:size(B0ACCF_TABLE,1)) = B0ACCF_TABLE
       B1ACCF(1:size(B1ACCF_TABLE,1)) = B1ACCF_TABLE
       B0BCCF(1:size(B0BCCF_TABLE,1)) = B0BCCF_TABLE
       B1BCCF(1:size(B1BCCF_TABLE,1)) = B1BCCF_TABLE
       B0ASTD(1:size(B0ASTD_TABLE,1)) = B0ASTD_TABLE
       B1BSTD(1:size(B1BSTD_TABLE,1)) = B1BSTD_TABLE
       REGNBK = SETTINGS%REGNBK
    case (HEIGHT_UT)
       HT1(1:size(HT1_TABLE,1)) = HT1_TABLE
       HT2(1:size(HT2_TABLE,1)) = HT2_TABLE
       SIGMAR(1:size(SIGMAR_TABLE,1)) = SIGMAR_TABLE
       BREAK(1:size(BREAK_TABLE,1)) = BREAK_TABLE
       REGNBK = SETTINGS%REGNBK
    end select

    S0 = 55329D0
    SS = 55329.
    LSCRN = .false.
    JOSCRN = 6
    JOSUME = 13
    KOLIST = 27
    FSTOPEN = .false.
  end subroutine LOAD_STAND_DEFAULTS

end module BLKDAT_FAMILY_MOD
