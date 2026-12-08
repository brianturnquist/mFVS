!=======================================!
!   Initialize growth model variables   !
!=======================================!
! Provenance (USFS FVS c2105365):
!   GRINIT_AK ak/grinit.f AK
!   GRINIT_BM bm/grinit.f BM
!   GRINIT_CA ca/grinit.f CA
!   GRINIT_BC canada/bc/grinit.f BC
!   GRINIT_ON canada/on/grinit.f ON
!   GRINIT_CI ci/grinit.f CI
!   GRINIT_CR cr/grinit.f CR
!   GRINIT_EC ec/grinit.f EC
!   GRINIT_EM em/grinit.f EM
!   GRINIT_IE ie/grinit.f IE
!   GRINIT_KT kt/grinit.f KT
!   GRINIT_NC nc/grinit.f NC
!   GRINIT_OC oc/grinit.f OC
!   GRINIT_OP op/grinit.f OP
!   GRINIT_SN sn/grinit.f SN
!   GRINIT_SO so/grinit.f SO
!   GRINIT_TT tt/grinit.f TT
!   GRINIT_UT ut/grinit.f UT
!   GRINIT_LS ls/grinit.f CS, LS, NE | vbase/grinit_ls_mod.f90
!   GRINIT_VBASE wc/grinit.f PN, WC | vbase/grinit_vbase_mod.f90
!   GRINIT_WS ws/grinit.f WS
! CS and NE also use the ls/grinit.f form. PN and WC use the wc/grinit.f
! form, with their own location defaults.
module GRINIT_FAMILY_MOD
  use NATIVE_EXTENTS_MOD, only: MAXSP_ON
  use METRIC_MOD, only: CMtoFT, CMtoIN
  implicit none
  private
  public :: GRINIT_FAMILY

  ! Initializer options select the fields to write as well as their values.
  ! Several regions intentionally leave a field in its prior state.
  integer, parameter :: US_VOLUME_CODES = 0
  integer, parameter :: BEC_VOLUME_CODES = 1
  integer, parameter :: KEEP_VOLUME_CODES = 2
  integer, parameter :: REAL_ZERO = 0
  integer, parameter :: SHORT_ZERO = 1
  integer, parameter :: DEFER_SDI = 2
  integer, parameter :: US_DIAMETER_FIRST = 1
  integer, parameter :: BC_DIAMETER_FIRST = 2
  integer, parameter :: ON_DIAMETER_FIRST = 3
  integer, parameter :: DEFER_DIAMETER = 0
  integer, parameter :: SET_STUMP = 0
  integer, parameter :: DEFER_STUMP = 1
  integer, parameter :: SET_STUMP_AND_DIAMETER = 2
  integer, parameter :: SET_MINIMUM = 1
  integer, parameter :: SKIP_LIMITS = 2
  integer, parameter :: SET_STUMP_TOP_MINIMUM = 3
  integer, parameter :: SET_STUMP_MINIMUM_TOP = 4
  integer, parameter :: SET_TOP_MINIMUM = 5
  integer, parameter :: HEIGHT_DIAMETER_OFF = 0
  integer, parameter :: HEIGHT_DIAMETER_ON = 1
  integer, parameter :: HEIGHT_DIAMETER_AND_BA_FLAG = 2
  integer, parameter :: HEIGHT_DIAMETER_BY_SPECIES = 3
  integer, parameter :: SITE_AND_BA_FLAG = 0
  integer, parameter :: SHORT_ZERO_AND_SITE = 1
  integer, parameter :: SDI_AND_SITE = 2
  integer, parameter :: SDI_AND_SITE_ONLY = 3
  integer, parameter :: BA_FLAG_ONLY = 4
  integer, parameter :: SITE_AND_STAND_STAGE = 5
  integer, parameter :: NO_SPECIES_ADJUSTMENT = 0
  integer, parameter :: BLUE_MOUNTAINS_HEIGHT_DIAMETER = 1
  integer, parameter :: CENTRAL_IDAHO_HEIGHT_DIAMETER = 2
  integer, parameter :: TETON_VOLUME_AND_HEIGHT = 3
  integer, parameter :: UTAH_HEIGHT_AND_VOLUME = 4
  integer, parameter :: CALC_SDI_ONLY = 0
  integer, parameter :: ADJUST_SPECIES_SEVEN = 1
  integer, parameter :: ADJUST_SPECIES_ELEVEN = 2
  integer, parameter :: ADJUST_BC_SPECIES_SEVEN = 3
  integer, parameter :: KEEP_CALC_SDI = 4
  integer, parameter :: ADJUST_CI_SPECIES_SEVEN = 5
  integer, parameter :: RESET_INITIAL_BA = 6
  integer, parameter :: RESET_INITIAL_STAGE = 7
  integer, parameter :: COMPRESSION_AND_YEAR_ENDS = 0
  integer, parameter :: COMPRESSION_ONLY = 1
  integer, parameter :: YEAR_ENDS_ONLY = 2
  integer, parameter :: COMPRESSION_AND_SN_DISTRICT = 3
  integer, parameter :: DENSITY_AGE_AK = 0
  integer, parameter :: DENSITY_AGE_US = 1
  integer, parameter :: DENSITY_AGE_BC = 2
  integer, parameter :: KEEP_DENSITY_AGE = 3

  type :: GROWTH_DEFAULTS
     integer :: LINKAGE_DEFAULTS = US_VOLUME_CODES
     integer :: EARLY_SDI_RESET = REAL_ZERO
     character(len=11) :: VOLUME_EQUATION = '           '
     real :: STMP = 1.0
     real :: MERCH_TOP = 0.
     real :: MERCH_MINIMUM = 7.0
     integer :: TOP_AND_DIAMETER = US_DIAMETER_FIRST
     real :: FRMCLS = 0.0
     logical :: SET_CUBIC_FIRST = .false.
     integer :: METHB = 6
     logical :: SET_CUBIC_SECOND = .true.
     integer :: METHC = 6
     real :: BFSTMP = 1.0
     integer :: CUBIC_STUMP_FIRST = DEFER_STUMP
     real :: BFTOPD = 0.
     logical :: SET_CUBIC_TOP_FIRST = .false.
     real :: SCFTOPD_EARLY = 0.0
     real :: BFMIND = 0.
     logical :: USE_NATIVE_METRIC_DIAMETER = .false.
     integer :: CUBIC_LIMIT_ORDER = SET_STUMP_TOP_MINIMUM
     real :: SECONDARY_STUMP = 1.0
     real :: SECONDARY_TOP = 0.
     real :: SECONDARY_MINIMUM = 0.
     integer :: HEIGHT_DIAMETER_MODE = HEIGHT_DIAMETER_OFF
     logical :: SET_SITE_EARLY = .false.
     integer :: SITE_INITIALIZATION = SITE_AND_BA_FLAG
     integer :: JSPIN = 3
     integer :: SPECIES_ADJUSTMENTS = NO_SPECIES_ADJUSTMENT
     logical :: LZEIDE = .true.
     integer :: SDI_AND_DIAMETER = CALC_SDI_ONLY
     logical :: SET_SECONDARY_CUBIC_MIN = .true.
     logical :: SET_MAI_EARLY = .false.
     logical :: SET_MAI_AFTER_GROWING_SPACE = .true.
     real :: RMAI = 50.0
     logical :: CLEAR_PERMANENT_PLOT_FLAG = .false.
     integer :: IY = -1
     logical :: SET_YEAR_ENDS_EARLY = .false.
     logical :: SET_STAND_ORIGIN = .true.
     real :: ASPECT = 0.
     logical :: CLEAR_FIA_NVB_FLAG = .true.
     real :: AUTMAX = 60.0
     real :: AUTMIN = 45.0
     real :: BAF = 40.
     real :: BAMAX = 0.0
     real :: DGSD = 2.0
     real :: ELEV = 0.
     real :: FINT = 10.
     real :: FINTM = 5.0
     integer :: ICL4 = 2
     integer :: ICL5 = 999
     integer :: IFINT = 10
     integer :: IFOR = 1
     integer :: IGL = 1
     logical :: SET_CI_FOREST_INDEX = .false.
     integer :: ITYPE = 0
     logical :: SET_POINT_COMPRESSION_EARLY = .false.
     integer :: COMPRESSION_AND_YEARS = COMPRESSION_AND_YEAR_ENDS
     logical :: RESET_CALIBRATION_UNIT = .true.
     real :: SLOPE = 5.0
     real :: TLAT = 0.
     real :: TLONG = 0.
     real :: SDIMAX = 0.0
     integer :: ISISP = 0
     integer :: IMODTY = 0
     integer :: DENSITY_AGE_DEFAULTS = DENSITY_AGE_US
     real :: DBHSDI = 0.
     logical :: SET_SPECIES_FALLBACK = .true.
     logical :: RESET_STAND_STAGE = .true.
     logical :: RESET_AK_PLOT_DENSITY = .false.
     logical :: RESET_STAND_AGE = .false.
     real :: DSTAG = 0.
     logical :: RESET_ORGANON = .false.
     integer :: VERSION = 0
     logical :: RESET_EASTERN_BASAL_AREA = .false.
  end type GROWTH_DEFAULTS

  type(GROWTH_DEFAULTS), parameter :: DEFAULTS_AK = GROWTH_DEFAULTS(MERCH_TOP=0.0, MERCH_MINIMUM=0.0, FRMCLS=32.0,&
       &CUBIC_STUMP_FIRST=SET_STUMP, BFTOPD=0.0, SET_CUBIC_TOP_FIRST=.true., BFMIND=0.0,&
       &CUBIC_LIMIT_ORDER=SET_MINIMUM, SECONDARY_STUMP=0.0, SECONDARY_TOP=0.0, SECONDARY_MINIMUM=0.0,&
       &CLEAR_PERMANENT_PLOT_FLAG=.true., BAF=62.5, IFOR=2, RESET_CALIBRATION_UNIT=.false.,&
       &DENSITY_AGE_DEFAULTS=DENSITY_AGE_AK, DBHSDI=0.0, RESET_AK_PLOT_DENSITY=.true.)

  type(GROWTH_DEFAULTS), parameter :: DEFAULTS_BC = GROWTH_DEFAULTS(LINKAGE_DEFAULTS=BEC_VOLUME_CODES,&
       &EARLY_SDI_RESET=DEFER_SDI, VOLUME_EQUATION='---       ', STMP=30.0*CMtoFT, MERCH_TOP=0.0,&
       &MERCH_MINIMUM=0.0, TOP_AND_DIAMETER=BC_DIAMETER_FIRST, METHB=999, METHC=999, BFSTMP=30.0*CMtoFT,&
       &BFTOPD=10.0*CMtoIN, BFMIND=17.5*CMtoIN, CUBIC_LIMIT_ORDER=SKIP_LIMITS, SECONDARY_STUMP=0.0,&
       &SECONDARY_TOP=0.0, SECONDARY_MINIMUM=0.0, HEIGHT_DIAMETER_MODE=HEIGHT_DIAMETER_ON,&
       &SITE_INITIALIZATION=SHORT_ZERO_AND_SITE, LZEIDE=.false., SDI_AND_DIAMETER=ADJUST_BC_SPECIES_SEVEN,&
       &SET_SECONDARY_CUBIC_MIN=.false., RMAI=0.0, SET_YEAR_ENDS_EARLY=.true., SET_STAND_ORIGIN=.false.,&
       &CLEAR_FIA_NVB_FLAG=.false., ELEV=38., ICL5=260, IFOR=4, IGL=2, ITYPE=4,&
       &COMPRESSION_AND_YEARS=COMPRESSION_ONLY, TLAT=50.0, TLONG=116., SDIMAX=555.0, ISISP=3,&
       &DENSITY_AGE_DEFAULTS=DENSITY_AGE_BC, RESET_STAND_STAGE=.false.)

  type(GROWTH_DEFAULTS), parameter :: DEFAULTS_BM = GROWTH_DEFAULTS(EARLY_SDI_RESET=SHORT_ZERO, MERCH_TOP=4.5,&
       &CUBIC_STUMP_FIRST=SET_STUMP, BFTOPD=4.5, SET_CUBIC_TOP_FIRST=.true., SCFTOPD_EARLY=4.5, BFMIND=7.0,&
       &CUBIC_LIMIT_ORDER=SET_MINIMUM, SECONDARY_STUMP=0.0, SECONDARY_TOP=0.0, SECONDARY_MINIMUM=7.0,&
       &SPECIES_ADJUSTMENTS=BLUE_MOUNTAINS_HEIGHT_DIAMETER, LZEIDE=.false., SDI_AND_DIAMETER=ADJUST_SPECIES_SEVEN,&
       &DGSD=1.5, ELEV=45., IFOR=4, TLAT=45., TLONG=118.)

  type(GROWTH_DEFAULTS), parameter :: DEFAULTS_CA = GROWTH_DEFAULTS(METHB=999, METHC=999,&
       &CUBIC_STUMP_FIRST=SET_STUMP, SET_CUBIC_TOP_FIRST=.true., SCFTOPD_EARLY=0., BFMIND=7.0,&
       &CUBIC_LIMIT_ORDER=SET_MINIMUM, SECONDARY_STUMP=0.0, SECONDARY_TOP=0.0, SECONDARY_MINIMUM=7.0,&
       &SDI_AND_DIAMETER=ADJUST_SPECIES_ELEVEN, DGSD=1.7, ELEV=35., IFOR=6, TLAT=42., TLONG=124.)

  type(GROWTH_DEFAULTS), parameter :: DEFAULTS_CI = GROWTH_DEFAULTS(EARLY_SDI_RESET=DEFER_SDI, MERCH_TOP=6.0,&
       &MERCH_MINIMUM=8.0, FRMCLS=80.0, METHB=999, METHC=999, BFTOPD=6.0, BFMIND=8.0, SECONDARY_TOP=6.0,&
       &SECONDARY_MINIMUM=8.0, HEIGHT_DIAMETER_MODE=HEIGHT_DIAMETER_ON, SITE_INITIALIZATION=SDI_AND_SITE,&
       &SPECIES_ADJUSTMENTS=CENTRAL_IDAHO_HEIGHT_DIAMETER, SDI_AND_DIAMETER=ADJUST_CI_SPECIES_SEVEN, RMAI=0.0,&
       &DGSD=1.7, ELEV=50., ICL5=260, IFOR=4, SET_CI_FOREST_INDEX=.true., ITYPE=4, TLAT=44., TLONG=114.)

  type(GROWTH_DEFAULTS), parameter :: DEFAULTS_CR = GROWTH_DEFAULTS(MERCH_TOP=0.0, MERCH_MINIMUM=0.0,&
       &TOP_AND_DIAMETER=DEFER_DIAMETER, FRMCLS=80.0, CUBIC_STUMP_FIRST=SET_STUMP_AND_DIAMETER, BFTOPD=0.0,&
       &BFMIND=0.0, CUBIC_LIMIT_ORDER=SET_TOP_MINIMUM, SECONDARY_STUMP=0.0, SECONDARY_TOP=0.0,&
       &SECONDARY_MINIMUM=0.0, HEIGHT_DIAMETER_MODE=HEIGHT_DIAMETER_ON, SDI_AND_DIAMETER=RESET_INITIAL_BA,&
       &BAMAX=0., IFOR=0, TLAT=38., TLONG=107., RESET_STAND_AGE=.true., DSTAG=1.)

  type(GROWTH_DEFAULTS), parameter :: DEFAULTS_CS = GROWTH_DEFAULTS(EARLY_SDI_RESET=SHORT_ZERO, STMP=0.5,&
       &MERCH_MINIMUM=0., FRMCLS=80.0)

  type(GROWTH_DEFAULTS), parameter :: DEFAULTS_EC = GROWTH_DEFAULTS(MERCH_TOP=4.5, BFTOPD=4.5, BFMIND=7.0,&
       &SECONDARY_TOP=4.5, SECONDARY_MINIMUM=7.0, LZEIDE=.false., SDI_AND_DIAMETER=ADJUST_SPECIES_SEVEN, DGSD=1.7,&
       &ELEV=45., TLAT=47., TLONG=121.)

  type(GROWTH_DEFAULTS), parameter :: DEFAULTS_EM = GROWTH_DEFAULTS(EARLY_SDI_RESET=DEFER_SDI, MERCH_TOP=4.5,&
       &FRMCLS=0., SET_CUBIC_FIRST=.true., METHB=999, SET_CUBIC_SECOND=.false., METHC=999, BFTOPD=4.5, BFMIND=7.0,&
       &SECONDARY_TOP=4.5, SECONDARY_MINIMUM=7.0, HEIGHT_DIAMETER_MODE=HEIGHT_DIAMETER_ON,&
       &SITE_INITIALIZATION=SHORT_ZERO_AND_SITE, LZEIDE=.false., SDI_AND_DIAMETER=ADJUST_SPECIES_SEVEN,&
       &SET_MAI_EARLY=.true., SET_MAI_AFTER_GROWING_SPACE=.false., SET_YEAR_ENDS_EARLY=.true., ELEV=55., ICL5=260,&
       &IFOR=2, ITYPE=29, COMPRESSION_AND_YEARS=COMPRESSION_ONLY, TLAT=46., TLONG=111., RESET_STAND_AGE=.true.)

  type(GROWTH_DEFAULTS), parameter :: DEFAULTS_IE = GROWTH_DEFAULTS(EARLY_SDI_RESET=DEFER_SDI, MERCH_TOP=4.5,&
       &METHB=999, METHC=999, BFTOPD=4.5, BFMIND=7.0, SECONDARY_TOP=4.5, SECONDARY_MINIMUM=7.0,&
       &HEIGHT_DIAMETER_MODE=HEIGHT_DIAMETER_ON, SITE_INITIALIZATION=SHORT_ZERO_AND_SITE, LZEIDE=.false.,&
       &SDI_AND_DIAMETER=ADJUST_SPECIES_SEVEN, RMAI=0.0, SET_YEAR_ENDS_EARLY=.true., ELEV=38., ICL5=260, IFOR=11,&
       &IGL=2, ITYPE=4, COMPRESSION_AND_YEARS=COMPRESSION_ONLY, TLAT=46., TLONG=116., SDIMAX=555.0, ISISP=3,&
       &RESET_STAND_AGE=.true.)

  type(GROWTH_DEFAULTS), parameter :: DEFAULTS_KT = GROWTH_DEFAULTS(EARLY_SDI_RESET=DEFER_SDI, MERCH_TOP=4.5,&
       &FRMCLS=80.0, METHB=999, METHC=999, BFTOPD=4.5, BFMIND=7.0, SECONDARY_TOP=4.5, SECONDARY_MINIMUM=7.0,&
       &HEIGHT_DIAMETER_MODE=HEIGHT_DIAMETER_ON, SITE_INITIALIZATION=SDI_AND_SITE_ONLY, LZEIDE=.false.,&
       &SDI_AND_DIAMETER=ADJUST_SPECIES_SEVEN, RMAI=0.0, SET_YEAR_ENDS_EARLY=.true., ASPECT=45., ELEV=35.,&
       &ICL5=571, IFOR=8, IGL=2, ITYPE=17, COMPRESSION_AND_YEARS=COMPRESSION_ONLY, SLOPE=30.0, TLAT=48.5,&
       &TLONG=116., SDIMAX=555.0)

  type(GROWTH_DEFAULTS), parameter :: DEFAULTS_LS = GROWTH_DEFAULTS(EARLY_SDI_RESET=SHORT_ZERO, STMP=0.5,&
       &MERCH_MINIMUM=0., FRMCLS=80.0, IFOR=5)

  type(GROWTH_DEFAULTS), parameter :: DEFAULTS_NC = GROWTH_DEFAULTS(MERCH_MINIMUM=0., METHB=999, METHC=999, IY=5,&
       &ELEV=45., RESET_CALIBRATION_UNIT=.false., TLAT=42., TLONG=123.)

  type(GROWTH_DEFAULTS), parameter :: DEFAULTS_NE = GROWTH_DEFAULTS(EARLY_SDI_RESET=SHORT_ZERO, STMP=0.5,&
       &MERCH_MINIMUM=0., FRMCLS=80.0, IFOR=2, RESET_EASTERN_BASAL_AREA=.true.)

  type(GROWTH_DEFAULTS), parameter :: DEFAULTS_OC = GROWTH_DEFAULTS(METHB=999, METHC=999, BFMIND=7.0,&
       &SECONDARY_MINIMUM=7.0, LZEIDE=.false., SDI_AND_DIAMETER=ADJUST_SPECIES_ELEVEN, IY=5, DGSD=0, ELEV=35.,&
       &FINT=5., ICL4=0, IFINT=5, IFOR=9, TLAT=42., TLONG=124., IMODTY=1, RESET_ORGANON=.true., VERSION=1)

  type(GROWTH_DEFAULTS), parameter :: DEFAULTS_ON = GROWTH_DEFAULTS(LINKAGE_DEFAULTS=KEEP_VOLUME_CODES,&
       &EARLY_SDI_RESET=SHORT_ZERO, STMP=30.0*CMtoFT, MERCH_TOP=0.0, MERCH_MINIMUM=0.0,&
       &TOP_AND_DIAMETER=ON_DIAMETER_FIRST, FRMCLS=80.0, METHB=8, METHC=8, BFSTMP=30.0*CMtoFT, BFTOPD=10.0*CMtoIN,&
       &BFMIND=0.0, USE_NATIVE_METRIC_DIAMETER=.true., CUBIC_LIMIT_ORDER=SKIP_LIMITS, SECONDARY_STUMP=0.0,&
       &SECONDARY_TOP=0.0, SECONDARY_MINIMUM=0.0, JSPIN=1, LZEIDE=.false., SDI_AND_DIAMETER=KEEP_CALC_SDI,&
       &SET_SECONDARY_CUBIC_MIN=.false., SET_STAND_ORIGIN=.false., CLEAR_FIA_NVB_FLAG=.false., IFOR=9,&
       &SET_POINT_COMPRESSION_EARLY=.true., COMPRESSION_AND_YEARS=YEAR_ENDS_ONLY,&
       &DENSITY_AGE_DEFAULTS=KEEP_DENSITY_AGE, SET_SPECIES_FALLBACK=.false., RESET_STAND_STAGE=.false.)

  type(GROWTH_DEFAULTS), parameter :: DEFAULTS_OP = GROWTH_DEFAULTS(MERCH_MINIMUM=0., LZEIDE=.false., IY=5,&
       &DGSD=0, ELEV=7., FINT=5., ICL4=0, IFINT=5, IFOR=4, TLAT=46., TLONG=123., RESET_ORGANON=.true.)

  type(GROWTH_DEFAULTS), parameter :: DEFAULTS_PN = GROWTH_DEFAULTS(MERCH_MINIMUM=0., LZEIDE=.false., DGSD=1.7,&
       &ELEV=7., IFOR=2, TLAT=46., TLONG=123.)

  type(GROWTH_DEFAULTS), parameter :: DEFAULTS_SN = GROWTH_DEFAULTS(EARLY_SDI_RESET=DEFER_SDI, STMP=0.5,&
       &MERCH_MINIMUM=0., FRMCLS=80.0, CUBIC_LIMIT_ORDER=SET_STUMP_MINIMUM_TOP,&
       &HEIGHT_DIAMETER_MODE=HEIGHT_DIAMETER_AND_BA_FLAG, SITE_INITIALIZATION=SDI_AND_SITE_ONLY, RMAI=0.0, IY=5,&
       &SET_YEAR_ENDS_EARLY=.true., FINT=5., FINTM=5., IFINT=5, IGL=2,&
       &COMPRESSION_AND_YEARS=COMPRESSION_AND_SN_DISTRICT, SDIMAX=0.)

  type(GROWTH_DEFAULTS), parameter :: DEFAULTS_SO = GROWTH_DEFAULTS(EARLY_SDI_RESET=SHORT_ZERO, MERCH_MINIMUM=9.0,&
       &METHB=999, METHC=999, BFMIND=9.0, SECONDARY_MINIMUM=9.0, SET_SITE_EARLY=.true.,&
       &SITE_INITIALIZATION=BA_FLAG_ONLY, ELEV=45., TLAT=42., TLONG=121.)

  type(GROWTH_DEFAULTS), parameter :: DEFAULTS_TT = GROWTH_DEFAULTS(MERCH_TOP=6.0, MERCH_MINIMUM=8.0, FRMCLS=80.0,&
       &BFTOPD=6.0, BFMIND=8.0, SECONDARY_TOP=6.0, SECONDARY_MINIMUM=8.0, HEIGHT_DIAMETER_MODE=HEIGHT_DIAMETER_ON,&
       &SPECIES_ADJUSTMENTS=TETON_VOLUME_AND_HEIGHT, SDI_AND_DIAMETER=RESET_INITIAL_BA, AUTMAX=35.0, AUTMIN=20.0,&
       &ELEV=65., IFOR=3, TLAT=44., TLONG=111., RESET_STAND_AGE=.true., DSTAG=1.)

  type(GROWTH_DEFAULTS), parameter :: DEFAULTS_UT = GROWTH_DEFAULTS(MERCH_TOP=6.0, MERCH_MINIMUM=8.0, FRMCLS=80.0,&
       &CUBIC_STUMP_FIRST=SET_STUMP, BFTOPD=6.0, SET_CUBIC_TOP_FIRST=.true., SCFTOPD_EARLY=6.0, BFMIND=8.0,&
       &CUBIC_LIMIT_ORDER=SET_MINIMUM, SECONDARY_STUMP=0.0, SECONDARY_TOP=0.0, SECONDARY_MINIMUM=8.0,&
       &HEIGHT_DIAMETER_MODE=HEIGHT_DIAMETER_ON, SPECIES_ADJUSTMENTS=UTAH_HEIGHT_AND_VOLUME,&
       &SDI_AND_DIAMETER=RESET_INITIAL_BA, AUTMAX=35.0, AUTMIN=20.0, ELEV=83., IFOR=3, TLAT=40., TLONG=112.,&
       &RESET_STAND_AGE=.true., DSTAG=1.)

  type(GROWTH_DEFAULTS), parameter :: DEFAULTS_WC = GROWTH_DEFAULTS(MERCH_MINIMUM=0., LZEIDE=.false., DGSD=1.7,&
       &ELEV=35., IFOR=6, TLAT=46., TLONG=122.)

  type(GROWTH_DEFAULTS), parameter :: DEFAULTS_WS = GROWTH_DEFAULTS(EARLY_SDI_RESET=SHORT_ZERO, MERCH_TOP=4.5,&
       &FRMCLS=80.0, BFTOPD=6.0, BFMIND=10.0, SECONDARY_TOP=6.0, SECONDARY_MINIMUM=10.0,&
       &HEIGHT_DIAMETER_MODE=HEIGHT_DIAMETER_BY_SPECIES, SITE_INITIALIZATION=SITE_AND_STAND_STAGE,&
       &SDI_AND_DIAMETER=RESET_INITIAL_STAGE, RMAI=0.0, ELEV=45., IFOR=6, TLAT=39., TLONG=120.,&
       &RESET_STAND_AGE=.true.)

  ! SPECIES LIST FOR ONTARIO - MINIMUM DIAM (CM)
  ! SET TO ZERO CM FOR ALL SPECIES. VALUES BELOW
  ! ARE OLD.
  ! MINIMUM TOP DIAMETER IS NOMINALLY 10 CM

  !     1 = JACK PINE (PJ) - 10 cm
  !     2 = SCOTCH PINE (PS)- 10 cm
  !     3 = RED PINE NATURAL (RN) -16 cm
  !     4 = RED PINE PLANTATION (RP)- 16 cm
  !     5 = WHITE PINE (PW)- 16 cm
  !     6 = WHITE SPRUCE (SW) - 10 cm
  !     7 = NORWAY SPRUCE (SN) - 10 cm
  !     8 = BALSAM FIR (BF)- 10 cm
  !     9 = BLACK SPRUCE (SB)- 10 cm
  !    10 = TAMARACK (TA)- 10 cm
  !    11 = N. WHITE CEDAR (CE)- 10 cm
  !    12 = EASTERN HEMLOCK (HE)- 16 cm
  !    13 = OTHER SOFTWOODS (SO) -10 cm
  !    14 = E. REDCEDAR (CR)- 10 cm
  !    15 = BLACK ASH (AB) - 20 cm
  !    16 = GREEN ASH (AR)- 20 cm
  !    17 = COTTONWOOD (CW)- 20 cm
  !    18 = SILVER MAPLE (MV)- 20 cm
  !    19 = RED MAPLE (MR)- 20 cm
  !    20 = BLACK CHERRY (CB)- 20 cm
  !    21 = AM. ELM (EW)- 20 cm
  !    22 = SLIPPERY ELM (ES)- 20 cm
  !    23 = ROCK ELM (ER)- 20 cm
  !    24 = YELLOW BIRCH (BY)- 20 cm
  !    25 = BASSWOOD (BD)- 20 cm
  !    26 = SUGAR MAPLE (MH)- 20 cm
  !    27 = BLACK MAPLE (MB)- 20 cm
  !    28 = AM. BEECH (BE)- 20 cm
  !    29 = WHITE ASH (AW)- 20 cm
  !    30 = WHITE OAK (OW)- 20 cm
  !    31 = SWAMP WHITE OAK (OP)- 20 cm
  !    32 = BURR OAK (OB)- 20 cm
  !    33 = CHINKAPIN OAK (OC)- 20 cm
  !    34 = RED OAK (OR)- 20 cm
  !    35 = BLACK OAK (BO)- 20 cm
  !    36 = PIN OAK (PN)- 20 cm
  !    37 = BITTERNUT HICKORY (HB)- 20 cm
  !    38 = PIGNUT HICKORY (HP)- 20 cm
  !    39 = SHAGBARK HICKORY (HU)- 20 cm
  !    40 = BIGTOOTH ASPEN (PG) -16 cm
  !    41 = QUAKING ASPEN (PT) - 16 cm
  !    42 = BALSAM POPLAR (PB) -16 cm
  !    43 = PAPER BIRCH (BW) - 16 cm
  !    44 = COMMERCIAL HARDWOODS (CH)- 20 cm
  !    45 = BUTTERNUT (BT)- 20 cm
  !    46 = BLACK WALNUT (WB)- 20 cm
  !    47 = E HOPHORNBEAM (IW)- 20 cm
  !    48 = BLACK LOCUST (LB)- 20 cm
  !    49 = NON-COMMERCIAL (NC)- 20 cm
  !    50 = BOXELDER (MH)- 20 cm
  !    51 = STRIPED MAPLE (MS)- 20 cm
  !    52 = MTN. MAPLE (MT)- 20 cm
  !    53 = AM. HORNBEAM (BB)- 20 cm
  !    54 = AM. CHESTNUT (CA) - 20 cm
  !    55 = HACKBERRY (BH)- 20 cm
  !    56 = FLOWERING DOGWOOD (DF)- 20 cm
  !    57 = HAWTHORN (HT)- 20 cm
  !    58 = APPLE SP. (ML)- 20 cm
  !    59 = BLACKGUM (GB)- 20 cm
  !    60 = SYCAMORE (SY)- 20 cm
  !    61 = PIN CHERRY (CP)- 20 cm
  !    62 = CHOKECHERRY (CC)- 20 cm
  !    63 = WHITE PLUM (PL)- 20 cm
  !    64 = WILLOW (WI)- 20 cm
  !    65 = BLACK WILLOW (WI)- 20 cm
  !    66 = DIAMOND WILLOW (WI)- 20 cm
  !    67 = SASSAFRAS (SS)- 20 cm
  !    68 = MTN. ASH (AM)- 20 cm
  !    69 = JACK PINE PLANTATION (JP) - 10 CM
  !    70 = WHITE PINE PLANTATION (WP) - 16 CM
  !    71 = WHITE SPRUCE PLANTATION (SP) - 10 CM
  !    72 = BLACK SPRUCE PLANTATION (BP) - 10 CM

  !   DATA ONMTD /
  !     >  10., 10., 16., 16., 16., 10., 10., 10., 10., 10.,
  !     >  10., 16., 10., 10., 20., 20., 20., 20., 20., 20.,
  !     >  20., 20., 20., 20., 20., 20., 20., 20., 20., 20.,
  !     >  20., 20., 20., 20., 20., 20., 20., 20., 20., 16.,
  !     >  16., 16., 16., 20., 20., 20., 20., 20., 20., 20.,
  !     >  20., 20., 20., 20., 20., 20., 20., 20., 20., 20.,
  !     >  20., 20., 20., 20., 20., 20., 20., 20., 10., 16.,
  !     >  10., 10. /
  real, parameter :: ONMTD(MAXSP_ON) = 0.0

contains

  subroutine GRINIT_FAMILY
    use VARCFG_MOD, only: CFG_VARIANTCD
    use DISPATCH_MOD, only: DISPATCH_UNBOUND
    implicit none

    select case (CFG_VARIANTCD)
    case ('AK')
       call INITIALIZE_GROWTH(DEFAULTS_AK)
    case ('BC')
       call INITIALIZE_GROWTH(DEFAULTS_BC)
    case ('BM')
       call INITIALIZE_GROWTH(DEFAULTS_BM)
    case ('CA')
       call INITIALIZE_GROWTH(DEFAULTS_CA)
    case ('CI')
       call INITIALIZE_GROWTH(DEFAULTS_CI)
    case ('CR')
       call INITIALIZE_GROWTH(DEFAULTS_CR)
    case ('CS')
       call INITIALIZE_GROWTH(DEFAULTS_CS)
    case ('EC')
       call INITIALIZE_GROWTH(DEFAULTS_EC)
    case ('EM')
       call INITIALIZE_GROWTH(DEFAULTS_EM)
    case ('IE')
       call INITIALIZE_GROWTH(DEFAULTS_IE)
    case ('KT')
       call INITIALIZE_GROWTH(DEFAULTS_KT)
    case ('LS')
       call INITIALIZE_GROWTH(DEFAULTS_LS)
    case ('NC')
       call INITIALIZE_GROWTH(DEFAULTS_NC)
    case ('NE')
       call INITIALIZE_GROWTH(DEFAULTS_NE)
    case ('OC')
       call INITIALIZE_GROWTH(DEFAULTS_OC)
    case ('ON')
       call INITIALIZE_GROWTH(DEFAULTS_ON)
    case ('OP')
       call INITIALIZE_GROWTH(DEFAULTS_OP)
    case ('PN')
       call INITIALIZE_GROWTH(DEFAULTS_PN)
    case ('SN')
       call INITIALIZE_GROWTH(DEFAULTS_SN)
    case ('SO')
       call INITIALIZE_GROWTH(DEFAULTS_SO)
    case ('TT')
       call INITIALIZE_GROWTH(DEFAULTS_TT)
    case ('UT')
       call INITIALIZE_GROWTH(DEFAULTS_UT)
    case ('WC')
       call INITIALIZE_GROWTH(DEFAULTS_WC)
    case ('WS')
       call INITIALIZE_GROWTH(DEFAULTS_WS)
    case default
       call DISPATCH_UNBOUND('GRINIT_FAMILY')
    end select
  end subroutine GRINIT_FAMILY

  subroutine INITIALIZE_GROWTH(SETTINGS)
    use VARCFG_MOD, only: CFG_MAXSP, CFG_MAXPLT, CFG_MAXTP1
    use DBINIT_MOD, only: DBINIT
    use LNKINT_MOD, only: LNKINT
    use SUMTAB_MOD, only: MAIFLG, NEWSTD, AGELST, TOTREM, BCYMAI
    use ECON_MOD, only: LECBUG, LECON
    use CWDCOM_MOD, only: LSPCWE, CWDL0, CWDL1, CWDL2, CWDL3, CWDS0, CWDS1, CWDS2, CWDS3, CWTDBH
    use CALCOM_MOD, only: NCALHT, FNMIN
    use COEFFS_MOD, only: IORDER, BJPHI, BJTHET, BFDEFT, BFLA0, BFLA1, CFDEFT, CFLA0, CFLA1, COR
    use HTCAL_MOD, only: LHCOR2, LHTCAL, IFINTH, IHTG, FINTH
    use MULTCM_MOD, only: XDMULT, XHMULT, XMDIA1, XMDIA2, XMMULT, XRDMLT, XRHMLT
    use VARCOM_MOD, only: PCOMX, LBAMAX, LFIXSD, LFLAGV, IBASP, ISILFT, MFLMSB, IABFLG, ISTAGF, MAXSDI, CEPMRT,&
       &CEPMSB, DHIMSB, DLOMSB, EFFMSB, QMDMSB, SLPMRT, SLPMSB, XMAXPT
    use VOLSTD_MOD, only: LSTATS, VEQNNB, VEQNNC, ALPHA, BFMIND, BFSTMP, BFTOPD, LOGDIA, LOGVOL
    use WORKCM_MOD, only: IWORK1
    use OPCOM_MOD, only: LEVUSE
    use PLOT_MOD, only: MGMID, ECOREG, CPVREF, NPLT, DBCN, IAGE, ICNTY, IFINT, IFOR, IFORTP, IGL, IMODTY, IPHREG,&
       &IPTINV, ISISP, ISTATE, ITYPE, JSPINDEF, KODFOR, KODTYP, MANAGD, NONSTK, NSITET, ISTDORG, JSPIN, ASPECT,&
       &ATAVH, ATBA, ATCCF, BAF, BRK, ELEV, FINT, FPA, GROSPC, OLDBA, ORMSQD, PMSDIL, PMSDIU, RELDM1, RMAI, SAMWT,&
       &SDIAC, SDIBC, SDIMAX, SLOPE, TFPA, TLAT, TLONG, BARANK, SDIDEF, SITEAR, SITETR
    use CONTRL_MOD, only: CFCTYPE, BFCTYPE, CALCSDI, NAMGRP, PTGNAME, LAUTON, LBKDEN, LBVOLS, LCVOLS, LDCOR2,&
       &LDUBDG, LFIA, LFIRE, LMORT, LPERM, LRCOR2, LSITE, LSUMRY, LZEIDE, MORDAT, NOTRIP, LFIANVB, LDGCAL,&
       &LEAVESP, LHTDRG, ICL4, ICL5, ICL6, IDG, IFST, IREC1, IREC2, ITHNPA, ITHNPI, ITHNPN, NCYC, NPTGRP, NSPGRP,&
       &IPTGRP, ISPGRP, ITABLE, IY, METHB, METHC, AUTMAX, AUTMIN, BAMAX, BAMIN, BFMIN, CCCOEF, CCCOEF2, CFMIN,&
       &DBHSDI, DBHSTAGE, DBHZEIDE, DGSD, DR016, EFF, FINTM, PBAWT, PCCFWT, PTPAWT, SCFMIN, SPCLWT, TCFMIN, TCWT,&
       &TRM, ATDR016, ODR016, DBHMIN, FRMCLS, SIZCAP, STMP, TOPD, SCFMIND, SCFTOPD, SCFSTMP, JOCALB
    use BCPLOT_MOD, only: BEC, LV2ATV, LV2HDR
    use CICOM_MOD, only: ICINDX
    use GGCOM_MOD, only: AGERNG, BAINIT, DSTAG, SEEDS, TPAT, BARK1, BARK2, BAU, BCLAS, TBA, TCLAS
    use ORGANON_MOD, only: LORGANON, LORGPREP, LORGVOLS, BHAGE, STAGE, VERSION, INDS, IORG, PTNO, SPECIES, TREENO,&
       &TWARNING, USER, BABT, CFSH, CFTD, CFTDHW, LOGLL, LOGML, LOGSH, LOGTA, LOGTD, MSDI_1, MSDI_2, OAHT, OCC,&
       &SITE_1, SITE_2, ACALIB, BART, CR1, CR2, DBH1, DGRO, EXPAN1, HGRO, HT1OR, MGEXP, MORTEXP, PN, RVARS, SCR1B, STOR,&
       &YSF, YST
    use SNCOM_MOD, only: ISEFOR, KODIST
    use TWIGCOM_MOD, only: EBAU
    implicit none

    include 'PRGPRM.f90'

    type(GROWTH_DEFAULTS), intent(in) :: SETTINGS
    integer :: I,J,K
    character(len=26) :: DBLK
    character(len=4) :: none
    character(len=2) :: ANINDEX
    data DBLK/'                          '/
    data none/'NONE'/

    select case (SETTINGS%LINKAGE_DEFAULTS)
    case (US_VOLUME_CODES)
       ECOREG = ''
       CFCTYPE = 'F'
       BFCTYPE = 'F'
    case (BEC_VOLUME_CODES)
       BEC%Region = "KAM"
       BEC%Zone = "ICH "
       BEC%Subzone = "mw2"
       BEC%Series = "1"
       BEC%FullName = "ICHmw2"
       BEC%PrettyName = "ICHmw2/01"

       !     INITIAL VALUES FOR "Version 2" active and processed; respectively

       LV2ATV = .false.
       LV2HDR = .false.
    end select

    call LNKINT

    do I = 1,CFG_MAXSP
       select case (SETTINGS%EARLY_SDI_RESET)
       case (REAL_ZERO)
          SDIDEF(I) = 0.0
       case (SHORT_ZERO)
          SDIDEF(I) = 0.
       end select
       IORDER(I) = 0
       COR(I) = 0.0
       XDMULT(I) = 1.
       XHMULT(I) = 1.
       XRDMLT(I) = 1.
       XRHMLT(I) = 1.
       XMMULT(I) = 1.
       XMDIA1(I) = 0.
       XMDIA2(I) = 99999.
       VEQNNB(I) = SETTINGS%VOLUME_EQUATION
       VEQNNC(I) = SETTINGS%VOLUME_EQUATION
       STMP(I) = SETTINGS%STMP
       ! Some growth regions set diameter limits before the form class.
       select case (SETTINGS%TOP_AND_DIAMETER)
       case (US_DIAMETER_FIRST)
          TOPD(I) = SETTINGS%MERCH_TOP
          DBHMIN(I) = SETTINGS%MERCH_MINIMUM
       case (BC_DIAMETER_FIRST)
          TOPD(I) = 10.0 * CMtoIN ! cm
          DBHMIN(I) = 17.5 * CMtoIN ! cm
          METHC(I) = 4 ! kozak volume estimation is Method 4
       case (ON_DIAMETER_FIRST)
          DBHMIN(I) = ONMTD(I) * CMtoIN
          TOPD(I) = 10.0     * CMtoIN
       end select
       FRMCLS(I) = SETTINGS%FRMCLS
       if (SETTINGS%SET_CUBIC_FIRST) then
          METHC(I) = 999
       end if
       METHB(I) = SETTINGS%METHB
       if (SETTINGS%SET_CUBIC_SECOND) then
          METHC(I) = SETTINGS%METHC
       end if
       BFSTMP(I) = SETTINGS%BFSTMP
       select case (SETTINGS%CUBIC_STUMP_FIRST)
       case (SET_STUMP)
          SCFSTMP(I) = 1.0
       case (SET_STUMP_AND_DIAMETER)
          SCFSTMP(I) = 1.0

          ! CF & BF LIMITS ARE DEPENDENT ON REGION AND MODEL TYPE.
          ! THEY WILL BE SET IN SITSET.

          DBHMIN(I) = 0.0
          TOPD(I) = 0.0
       end select
       BFTOPD(I) = SETTINGS%BFTOPD
       if (SETTINGS%SET_CUBIC_TOP_FIRST) then
          SCFTOPD(I) = SETTINGS%SCFTOPD_EARLY
       end if
       if (SETTINGS%USE_NATIVE_METRIC_DIAMETER) then
          BFMIND(I) = ONMTD(I)*CMtoIN
       else
          BFMIND(I) = SETTINGS%BFMIND
       end if
       select case (SETTINGS%CUBIC_LIMIT_ORDER)
       case (SET_MINIMUM)
          SCFMIND(I) = SETTINGS%SECONDARY_MINIMUM
       case (SET_STUMP_TOP_MINIMUM)
          SCFSTMP(I) = SETTINGS%SECONDARY_STUMP
          SCFTOPD(I) = SETTINGS%SECONDARY_TOP
          SCFMIND(I) = SETTINGS%SECONDARY_MINIMUM
       case (SET_TOP_MINIMUM)
          SCFTOPD(I) = SETTINGS%SECONDARY_TOP
          SCFMIND(I) = SETTINGS%SECONDARY_MINIMUM
       case (SET_STUMP_MINIMUM_TOP)
          SCFSTMP(I) = SETTINGS%SECONDARY_STUMP
          SCFMIND(I) = SETTINGS%SECONDARY_MINIMUM
          SCFTOPD(I) = SETTINGS%SECONDARY_TOP
       end select

       BFLA0(I) = 0.0
       BFLA1(I) = 1.0
       CFLA0(I) = 0.0
       CFLA1(I) = 1.0
       LDGCAL(I) = .true.
       LHTCAL(I) = .true.
       select case (SETTINGS%HEIGHT_DIAMETER_MODE)
       case (HEIGHT_DIAMETER_OFF)
          LHTDRG(I) = .false.
       case (HEIGHT_DIAMETER_ON)
          LHTDRG(I) = .true.
       case (HEIGHT_DIAMETER_AND_BA_FLAG)
          LHTDRG(I) = .false.
          IABFLG(I) = 1
       case (HEIGHT_DIAMETER_BY_SPECIES)
          select case (I)
          case(9:10,12,14:17,19:20,25:27,41)
             LHTDRG(I) = .false.
          case default
             LHTDRG(I) = .true.
          end select
       end select
       BARANK(I) = 0.0
       if (SETTINGS%SET_SITE_EARLY) then
          SITEAR(I) = 0.0
       end if
       MAXSDI(I) = 0
       select case (SETTINGS%SITE_INITIALIZATION)
       case (SITE_AND_BA_FLAG)
          SITEAR(I) = 0.0
          IABFLG(I) = 1
       case (SHORT_ZERO_AND_SITE)
          SDIDEF(I) = 0.
          SITEAR(I) = 0.
          IABFLG(I) = 1
       case (SDI_AND_SITE)
          SDIDEF(I) = 0.
          SITEAR(I) = 0.0
          IABFLG(I) = 1
       case (SDI_AND_SITE_ONLY)
          SDIDEF(I) = 0.
          SITEAR(I) = 0.
       case (BA_FLAG_ONLY)
          IABFLG(I) = 1
       case (SITE_AND_STAND_STAGE)
          SITEAR(I) = 0.0
          IABFLG(I) = 1
          ISTAGF(I) = 0
       end select
       LSPCWE(I) = .false.
       CWDS0(I) = 0.
       CWDS1(I) = 0.
       CWDS2(I) = 0.
       CWDS3(I) = 2.
       CWDL0(I) = 0.
       CWDL1(I) = 0.
       CWDL2(I) = 0.
       CWDL3(I) = 2.
       CWTDBH(I) = 0.
       SIZCAP(I,1) = 999.
       SIZCAP(I,2) = 1.
       SIZCAP(I,3) = 0.
       SIZCAP(I,4) = 999.
       JSPIN(I) = SETTINGS%JSPIN
       LEAVESP(I) = .false.
       5 continue

    end do
    select case (SETTINGS%SPECIES_ADJUSTMENTS)
    case (BLUE_MOUNTAINS_HEIGHT_DIAMETER)
       LHTDRG(6) = .true.
       LHTDRG(11) = .true.
       LHTDRG(12) = .true.
       LHTDRG(15) = .true.
    case (CENTRAL_IDAHO_HEIGHT_DIAMETER)
       LHTDRG(15) = .false.
    case (TETON_VOLUME_AND_HEIGHT)
       DBHMIN(7) = 7.0
       BFMIND(7) = 7.0
       SCFMIND(7) = 7.0
       LHTDRG(13) = .false.
       LHTDRG(16) = .false.
    case (UTAH_HEIGHT_AND_VOLUME)
       LHTDRG(20) = .false.
       LHTDRG(21) = .false.
       DBHMIN(7) = 7.0
       BFMIND(7) = 7.0
       SCFMIND(7) = 7.0
    end select
    LFLAGV = .false.
    LBAMAX = .false.
    LZEIDE = SETTINGS%LZEIDE
    select case (SETTINGS%SDI_AND_DIAMETER)
    case (CALC_SDI_ONLY)
       CALCSDI = ' '
    case (ADJUST_SPECIES_SEVEN)
       CALCSDI = ' '
       DBHMIN(7) = 6.0
       BFMIND(7) = 6.0
       SCFMIND(7) = 6.0
    case (ADJUST_SPECIES_ELEVEN)
       CALCSDI = ' '
       DBHMIN(11) = 6.0
       BFMIND(11) = 6.0
       SCFMIND(11) = 6.0
    case (ADJUST_BC_SPECIES_SEVEN)
       CALCSDI = ' '
       DBHMIN(7) = 12.5 * CMtoIN ! PL uses 12.5 cm
       BFMIND(7) = 12.5 * CMtoIN ! cm not used, but to be consistent
    case (ADJUST_CI_SPECIES_SEVEN)
       CALCSDI = ' '
       DBHMIN(7) = 7.0
       BFMIND(7) = 7.0
       SCFMIND(7) = 7.0
    case (RESET_INITIAL_BA)
       CALCSDI = ' '

       BAINIT = 0.0
    case (RESET_INITIAL_STAGE)
       CALCSDI = ' '
       DSTAG = 1.0
       BAINIT = 0.0
    end select
    CFMIN = 0.
    if (SETTINGS%SET_SECONDARY_CUBIC_MIN) then
       SCFMIN = 0.
    end if
    TCFMIN = 0.
    BFMIN = 0.
    BAMIN = 0.
    TCWT = 0.
    SPCLWT = 0.
    PBAWT = 0.
    PCCFWT = 0.
    PTPAWT = 0.
    if (SETTINGS%SET_MAI_EARLY) then
       RMAI = 50.0
    end if
    IREC1 = 0
    if (SETTINGS%SET_MAI_AFTER_GROWING_SPACE) then
       RMAI = SETTINGS%RMAI
    end if
    IREC2 = CFG_MAXTP1
    ITHNPI = 1
    ITHNPN = -1
    ITHNPA = 0
    if (SETTINGS%CLEAR_PERMANENT_PLOT_FLAG) then
       LPERM = .false.
    end if

    do I = 1,MAXCYC
       IY(I) = SETTINGS%IY
       10 continue
    end do
    if (SETTINGS%SET_YEAR_ENDS_EARLY) then
       IY(1) = 0
       IY(MAXCY1) = -1
    end if
    do K = 1,7
       ITABLE(K) = 0
       11 continue
    end do
    MANAGD = 0
    if (SETTINGS%SET_STAND_ORIGIN) then
       ISTDORG = 0
    end if
    ALPHA = 0.05
    BJPHI = 0.74
    BJTHET = 0.42
    ASPECT = SETTINGS%ASPECT
    LAUTON = .false.
    LFIA = .false.
    if (SETTINGS%CLEAR_FIA_NVB_FLAG) then
       LFIANVB = .false.
    end if
    AUTMAX = SETTINGS%AUTMAX
    AUTMIN = SETTINGS%AUTMIN
    BAF = SETTINGS%BAF
    BAMAX = SETTINGS%BAMAX
    BRK = 5.0
    DGSD = SETTINGS%DGSD
    EFF = 1.0
    ELEV = SETTINGS%ELEV
    FINT = SETTINGS%FINT
    FINTH = 5.
    FINTM = SETTINGS%FINTM
    FPA = 300.
    IAGE = 0
    IWORK1(1) = 0
    ICL4 = SETTINGS%ICL4
    ICL5 = SETTINGS%ICL5
    ICL6 = 0
    IDG = 0
    IFINT = SETTINGS%IFINT
    IFINTH = 5
    IFOR = SETTINGS%IFOR
    KODFOR = 0
    IFST = 1
    IGL = SETTINGS%IGL
    IHTG = 0
    IPTINV = -9999
    if (SETTINGS%SET_CI_FOREST_INDEX) then
       ICINDX = 21
    end if
    ITYPE = SETTINGS%ITYPE
    KODTYP = 0
    if (SETTINGS%SET_POINT_COMPRESSION_EARLY) then
       PCOMX = '        '
    end if
    CPVREF = '          '
    select case (SETTINGS%COMPRESSION_AND_YEARS)
    case (COMPRESSION_AND_YEAR_ENDS)
       PCOMX = '        '
       IY(1) = 0
       IY(MAXCY1) = -1
    case (COMPRESSION_ONLY)
       PCOMX = '        '
    case (YEAR_ENDS_ONLY)
       IY(1) = 0
       IY(MAXCY1) = -1
    case (COMPRESSION_AND_SN_DISTRICT)
       PCOMX = '        '
       KODIST = 6
       ISEFOR = 0
    end select
    LDCOR2 = .false.
    LDUBDG = .false.
    LEVUSE = .true.
    LFIXSD = .false.
    LHCOR2 = .false.
    LRCOR2 = .false.
    LSUMRY = .false.
    MGMID = none
    MORDAT = .false.
    LSTATS = .false.
    LMORT = .false.
    LBVOLS = .false.
    LCVOLS = .false.
    LFIRE = .false.
    LSITE = .false.
    if (SETTINGS%RESET_CALIBRATION_UNIT) then
       JOCALB = 0
    end if
    GROSPC = -1.0
    NCYC = 0
    NONSTK = -9999
    NOTRIP = .false.
    NPLT = DBLK
    DBCN = ' '
    SAMWT = -1E25
    SLOPE = SETTINGS%SLOPE
    TLAT = SETTINGS%TLAT
    TLONG = SETTINGS%TLONG
    ISTATE = 0
    ICNTY = 0
    TFPA = 0.0
    TRM = 1.
    LBKDEN = .false.
    RELDM1 = 0.
    OLDBA = 0.
    ATAVH = 0.
    ATBA = 0.
    ATCCF = 0.
    ORMSQD = 0.
    SDIMAX = SETTINGS%SDIMAX
    SDIBC = 0.
    SDIAC = 0.
    ISISP = SETTINGS%ISISP
    PMSDIL = 55.
    PMSDIU = 85.
    SLPMRT = 0.0
    CEPMRT = 0.0
    IBASP = 0
    IMODTY = SETTINGS%IMODTY
    IPHREG = 0
    IFORTP = 0
    FNMIN = 5.
    NCALHT = 5
    ISILFT = 0
    QMDMSB = 999.
    SLPMSB = 0.
    CEPMSB = 0.
    EFFMSB = 0.90
    DLOMSB = 0.
    DHIMSB = 999.
    MFLMSB = 1
    select case (SETTINGS%DENSITY_AGE_DEFAULTS)
    case (DENSITY_AGE_AK)
       DBHZEIDE = 0.0
       DBHSTAGE = 0.0
       DR016 = 0.
       ODR016 = 0.
       ATDR016 = 0.
    case (DENSITY_AGE_US)
       DBHZEIDE = 0.
       DBHSTAGE = 0.
       DR016 = 0.
       ODR016 = 0.
       ATDR016 = 0.
    case (DENSITY_AGE_BC)
       DBHZEIDE = 0.
       DBHSTAGE = 0.
       DR016 = 0.
    end select
    DBHSDI = SETTINGS%DBHSDI
    if (SETTINGS%SET_SPECIES_FALLBACK) then
       JSPINDEF = 0
       CCCOEF = 1.0
       CCCOEF2 = 1.0
    end if

    do J = 1,9
       do K = 1,CFG_MAXSP
          BFDEFT(J,K) = 0.0
          CFDEFT(J,K) = 0.0
          20 continue
       end do
       30 continue
    end do
    do I = 1,21
       do J = 1,3
          LOGDIA(I,J) = 0.
          35 continue
       end do
       40 continue
    end do
    do I = 1,7
       do J = 1,20
          LOGVOL(I,J) = 0.
          45 continue
       end do
       50 continue
    end do
    LECBUG = .false.

    LECON = .false.
    call DBINIT
    MAIFLG = 0
    NEWSTD = 0
    TOTREM = 0.
    AGELST = 0.
    do I = 1,MAXCY1
       BCYMAI(I) = 0.
       60 continue
    end do

    NPTGRP = 0
    NSPGRP = 0
    do I = 1,30
       do J = 1,52
          ISPGRP(I,J) = 0
          IPTGRP(I,J) = 0
          65 continue
       end do
       70 continue
    end do
    do I = 1,30
       write(ANINDEX,'(I2)') I
       NAMGRP(I) = 'GROUP'//TRIM(ADJUSTL(ANINDEX))
       PTGNAME(I) = 'PTGROUP'//TRIM(ADJUSTL(ANINDEX))
    end do
    NSITET = 0
    do I = 1,MAXSTR
       do J = 1,6
          SITETR(I,J) = 0.
          74 continue
       end do
       75 continue
    end do
    if (SETTINGS%RESET_STAND_STAGE) then
       do I = 1,CFG_MAXSP
          ISTAGF(I) = 0
       end do
    end if
    if (SETTINGS%RESET_AK_PLOT_DENSITY) then
       do I = 1,CFG_MAXPLT
          XMAXPT(I) = 0.0
       end do
    end if
    if (SETTINGS%RESET_STAND_AGE) then
       do I = 1,CFG_MAXSP
          TBA(I) = 0.0
          do J = 1,41
             if (I .eq.1) BAU(J) = 0.0
             BCLAS(I,J) = 0.0
             TCLAS(I,J) = 0.0
          end do
       end do
       AGERNG = 0.
       SEEDS = 0.
       BARK1 = 0.
       BARK2 = 0.
       TPAT = 0.
       DSTAG = SETTINGS%DSTAG
    end if
    if (SETTINGS%RESET_ORGANON) then
       LORGANON = .true. ! THE GROWTH AND MORTALITY DLL IS ACTIVE
       LORGVOLS = .false. ! THE VOLUME DLL IS NOT BEING USED.
       LORGPREP = .false. ! TREE DATA HAS NOT GONE THROUGH THE PREPARATION PROCESS
       VERSION = SETTINGS%VERSION
       STAGE = 0 ! total stand age (even aged only)
       BHAGE = 0 ! breast height age
       SITE_1 = 0.0 ! the default site index dependant on variant
       SITE_2 = 0.0 ! the default site index dependant on variant
       MSDI_1 = 0.0
       MSDI_2 = 0.0
       MSDI_2 = 0.0
       INDS(1) = 1 ! HEIGHT CALIBRATION ON
       INDS(2) = 1 ! HEIGHT-TO-CROWN BASE CALIBRATION ON
       INDS(3) = 1 ! DIAMETER GROWTH CALIBRATION ON
       INDS(4) = 1 ! STAND IS EVEN-AGED
       INDS(5) = 0 ! ORGANON TRIPLING OFF
       INDS(6) = 0 ! STAND HAS NOT BEEN PRUNED
       INDS(7) = 0 ! STAND HAS NOT BEEN THINNED
       INDS(8) = 0 ! STAND HAS NOT BEEN FERTILIZED
       INDS(9) = 1 ! USE SDI-BASED MORTALITY
       INDS(10) = 0 ! WOOD QUALITY VARIABLES ARE NOT BEING COMPUTED.
       INDS(11) = 0 ! OVERSTORY TREES WERE NOT REMOVED AT START OF CURRENT CYCLE
       INDS(12) = 0 ! INGROWTH WAS NOT ADDED AT START OF GROWTH CYCLE
       INDS(13) = 0 ! MAJOR CONIFER TREES WERE NOT CUT AT BEGINNING OF CYCLE
       INDS(14) = 0 ! NOT PLANTED WITH GENETIC IMPROVED STOCK
       INDS(15) = 0 ! STAND IS NOT INFECTED WITH SWISS NEEDLE CAST
       do I = 16,30
          INDS(I) = 0
       end do
       do I = 1,30
          RVARS(I) = 0.0
       end do
       do I = 1,18
          ACALIB(1,I) = 1.0
          ACALIB(2,I) = 1.0
          ACALIB(3,I) = 1.0
       end do
       do I = 1,2000
          IORG(I) = 0
          TREENO(I) = 0
          PTNO(I) = 0
          SPECIES(I) = 0
          DBH1(I) = 0.0
          HT1OR(I) = 0.0
          CR1(I) = 0.0
          SCR1B(I) = 0.0
          EXPAN1(I) = 0.0
          MGEXP(I) = 0.0
          USER(I) = 0
          TWARNING(I) = 0
          ! CROWN can read these before ORGANON has run for the stand.
          DGRO(I) = 0.0
          HGRO(I) = 0.0
          MORTEXP(I) = 0.0
          CR2(I) = 0.0
       end do
       CFTD = 0.0 ! SOFTWOODS CF TOP DIAMETER, IN INCHES.
       CFSH = 0.0 ! SOFTWOODS CF STUMP HEIGHT, IN FEET.
       CFTDHW = 0.0 ! HARDWOODS CF TOP DIAMETER, IN INCHES.
       LOGTD = 6.0 ! BF LOG TOP DIAMETER, IN INCHES.
       LOGTA = 8.0 ! BF LOG TRIM, IN INCHES.
       LOGSH = 0.5 ! BF STUMP HEIGHT, IN FEET.
       LOGLL = 32.0 ! BF TARGET LOG LENGTH, IN FEET.
       LOGML = 8.0 ! BF MINIMUM LOG LENGTH, IN FEET.
       do I = 1,30
          STOR(I) = 0.0
       end do
       do I = 1,5
          YST(I) = 0.0
          BART(I) = 0.0
       end do
       BABT = 0.0
       do I = 1,5
          YSF(I) = 0.0
          PN(I) = 0.0
       end do
       OCC = 0.
       OAHT = 0.
    end if
    if (SETTINGS%RESET_EASTERN_BASAL_AREA) then
       do I = 1,50
          EBAU(I) = 0.
       end do
    end if
    return
  end subroutine INITIALIZE_GROWTH

end module GRINIT_FAMILY_MOD
