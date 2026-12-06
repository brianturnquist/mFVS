!============================================!
!   Initialize establishment model defaults   !
!============================================!
! Both establishment implementations initialize the report unit and
! the same two seed values. Only the full ESTB model sets the habitat
! and site-preparation coefficients. Each BLKINIT calls ESBLKD at the
! original stage of variant selection, after the dispatchers are bound.
!
! Upstream provenance (USDAForestService/ForestVegetationSimulator).
! Last reconciled upstream commit: c2105365 (MRG01).
!   ESBLKD_*_ESTB  estb/esblkd.f  AK, CI, EM, IE, KT
!   ESBLKD_*_STRP  strp/esblkd.f  BC, BM, CA, CR, CS, EC, LS, NC, NE, OC, ON, OP, PN, SN, SO, TT, UT, WC, WS
module ESBLKD_FAMILY_MOD
  implicit none
  private
  public :: ESBLKD_FAMILY

  integer, parameter :: ESBLKD_REPORT_UNIT = 17
  double precision, parameter :: ESBLKD_SEED = 55329D0
  real, parameter :: ESBLKD_RESET_SEED = 55329.0

    !     COEFFICIENTS FOR P(SITE PREPS) BY PREP AND SERIES.
    !     SITE PREP--> NONE     MECH     BURN     ROAD

  real, parameter :: ESBLKD_XPREP_ESTB(4,5) = reshape([real :: 0.0,     0.0,     0.0,     0.0,&
         &0.085732,-0.226844, 0.087087,0.620176,&
         &0.151164,-0.605840,-0.097998,1.390994,&
         &0.680760,-0.832692,-0.756665,0.951442,&
         &0.203387,-0.305596,-0.263820,0.995664], [4,5])

    !     CHAB HOLDS CONSTANTS FOR P(ADVANCE SPECIES) BY HABITAT TYPE
    !     H.T:1,9     2,10    3,11    4,12    5,13    6,14    7,15     8,16
    !     ONLY USED IN **ESPADV.F***

  real, parameter :: ESBLKD_CHAB_ESTB(16,10) = reshape([real :: &
         &0.0,  0.0,  0.0,  0.0,  0.0,-1.224798,  0.0,-1.224798,&
         &-.4296644,-1.224798,0.0,-1.224798,-.4296644,0.0,-.4296644,0.0,&
         &0.0,    0.0,    0.0,    0.0,1.4934765, 0.0,    0.0,    0.0,&
         &0.0,    0.0,    0.0,1.4934765,    0.0,    0.0,    0.0,    0.0,&
         &0.0, 0.0, 0.0, 0.0,-0.6200184,-0.6200184,-1.1547343,-1.1547343,&
         &-2.1232,-2.3086,-1.36119,-.13552,-1.36119,-1.36119,-1.36119,0.0,&
         &0.0,   0.0,   0.0,   0.0, 0.674118, 0.0, 0.0, -0.3889028,&
         &-.7004423,-.7004423,-1.587698,-2.06589,spread(-0.8935856,1,2),-2.06589,0.0,&
         &spread(0.0,1,24),0.0,0.6572366,spread(0.0,1,6),&
         &1.9319803,  0.0,  0.0,  0.0,  0.0,1.3270519,1.3270519,    0.0,&
         &0.0,0.0,1.9319803,1.9319803,0.0,0.0,1.3270519,0.0,     spread(0.0,1,16),&
         &spread(0.0,1,8),&
         &0.0,1.404156,2.40966,2.40966,2.40966,2.40966,3.23979,3.23979,&
         &0.0, 0.0, 0.0, 0.0,-2.5921190,-2.5921190,-2.5921190,-0.7036813,&
         &-2.5921190,  0.0,  0.0,  0.0,  0.0,  0.0,  0.0,  0.0], [16,10])

    !     CPRE HOLDS CONSTANTS FOR P(ADVANCE SPECIES) BY PLOT SITE PREP
    !     PREP-->     NONE    MECH      BURN       ROAD
    !     ONLY USED IN **ESPADV.F***

  real, parameter :: ESBLKD_CPRE_ESTB(4,10) = reshape([real :: 0.0,-0.8986977,-0.8739164,     0.0,&
         &0.0,    0.0,     0.0,     0.0,&
         &0.0,-0.9135126,-1.5960879,-1.2667466,&
         &0.0,-0.9944621,-1.9561505,-1.3659292,&
         &0.0,-1.1545026,-3.1841443,-1.4654944,&
         &0.0,-0.5937042,-1.3850973,-1.5701306,&
         &spread(0.0,1,4),0.0,-0.7526562,-0.9553895,-0.1442125,&
         &0.0,-0.7226382,-1.4396372, 0.0,&
         &0.0,-0.5682936,-0.7261403, 0.0], [4,10])

    !     DHAB HOLDS CONSTANTS FOR P(SUBSEQUENT SPECIES) BY HABITAT TYPE.
    !     H.T:1,9   2,10    3,11    4,12    5,13    6,14    7,15    8,16
    !     ONLY USED IN **ESPSUB.F***

  real, parameter :: ESBLKD_DHAB_ESTB(16,10) = reshape([real :: spread(0.0,1,8),&
         &0.6572202,1.0375612,  0.0,  0.0,  0.0,  0.0,  0.0,  0.0,&
         &.6603087, spread(0.0,1,3), spread(.6603087,1,2), spread(0.0,1,2),&
         &.7437406,.8959712,spread(.7381694,1,3),0.0,.7381694,0.0,&
         &spread(0.0,1,8),&
         &spread(0.0,1,2),-1.108112,spread(-0.1829031,1,2),spread(-1.108112,1,2),0.0,&
         &0.0,    0.0,    0.0,    0.0,    0.0,-0.2163169,   0.0, 0.0,&
         &.2288325,0.0,-2.442296,-2.442296,-.812497,spread(-2.442296,1,2),0.0,&
         &spread(0.0,1,24),0.0,-0.6403333,spread(0.0,1,6),&
         &spread(0.4017175,1,2),spread(-0.7714835,1,2),0.0,0.6710793,0.0,-0.7714835,&
         &-0.543113,-.0868212,1.7321693,0.6710793,-.6315747,&
         &1.7321693,.4315782,-.6315747,&
         &0.0,0.0,0.0,0.0,0.3424427,0.3424427,-0.7935050,-0.7935050,&
         &0.0,0.2115143, spread(0.0954259,1,4), spread(0.5586635,1,2),&
         &spread(0.0,1,8),&
         &0.0,1.285995,spread(1.036427,1,2),2.449334,1.036427,spread(2.449334,1,2),&
         &0.0,.6557608,.6557608,.6557608,-.3939905,0.0,-.3939905,.6557608,&
         &spread(0.0,1,8)], [16,10])

    !     DPRE HOLDS CONSTANTS FOR P(SUBSEQUENT SPECIES) BY SITE PREP.
    !     SITE PREP--> NONE     MECH     BURN     ROAD
    !     ONLY USED IN **ESPSUB.F***

  real, parameter :: ESBLKD_DPRE_ESTB(4,10) = reshape([real :: 0.0,0.1547952,0.0230249,0.5517443,&
         &0.0,0.9831529,1.1296833,1.5132390,&
         &0.0,0.2274977,0.4415658,0.6000910,&
         &0.0,0.1840748,0.0475563,0.5660518,&
         &0.0,0.2282684,0.6218803,0.6568975,&
         &0.0,0.6319225,1.0655327,1.4428914,&
         &0.0,0.6404021,0.3812159,0.7928200,&
         &0.0,1.1533183,1.0900837,1.4772912,&
         &0.0,0.2232152,0.1324877,0.9357350,&
         &0.0,0.6788768,0.7407734,0.8536627], [4,10])

    !     FHAB HOLDS CONSTANTS FOR P(EXCESS BY SPECIES) BY HABITAT TYPE.
    !     H.T:1,9   2,10     3,11    4,12     5,13    6,14     7,15     8,16
    !     ONLY USED IN **ESPXCS.F***

  real, parameter :: ESBLKD_FHAB_ESTB(16,10) = reshape([real :: &
         &spread(0.0,1,4),-0.6746051,-0.6746051,0.0,-0.6746051,&
         &0.0,  0.0, 0.0,-0.6746051,-0.6746051,  0.0,     0.0,   0.0,&
         &1.0573224,0.0,0.0,0.0,1.0573224,1.0573224,.4331883,0.0,&
         &.433188,1.2050298,1.556329,1.556329,1.556329,0.0,1.556329 ,0.0,&
         &.7860276,.7860276, 0.0, 0.0,  0.0,  0.0,  0.0, -.6077863,&
         &0.0,.4930977,-.6364138,.5219281,  0.0,-.6364138,  0.0,   0.0,&
         &0.0,   0.0,   0.0,  0.0,    0.0,-1.14939,-.5557902,-1.14939,&
         &0.0,    0.0,-2.43159,-2.43159,-.88282,-2.43159,-2.43159,0.0,&
         &spread(0.0,1,24),0.0,-0.4357035,spread(0.0,1,6),&
         &0.0,0.0,-1.675261,spread(-0.404111,1,4),-1.675261,&
         &-1.716393,-0.465368,spread(0.786260,1,2),-0.653006,0.786260,spread(-0.653006,1,2),&
         &0.0,   0.0,   0.0,  0.0,  0.0,   0.0,0.9266407,   0.0,&
         &1.859201,2.333042,.612418,.612418,1.852301,.0,1.852301,1.852301,&
         &spread(0.0,1,8),&
         &0.0,2.101272,spread(1.8053228,1,2),3.371353,0.0,3.371353,2.101272,&
         &0.0, 0.0, 0.0, 0.0,-0.8002471,-0.8002471,-1.6319422,-0.8002471,&
         &-1.9000533,  0.0,   0.0,  0.0,  0.0,  0.0,  0.0,   0.0], [16,10])

    !     FPRE HOLDS CONSTANTS FOR P(EXCESS BY SPECIES) BY SITE PREP METHOD
    !     SITE PREP-->    NONE     MECH      BURN      ROAD
    !     ONLY USED IN **ESPXCS.F***

  real, parameter :: ESBLKD_FPRE_ESTB(4,10) = reshape([real :: spread(0.0,1,4),0.0, 0.7580304, 0.6728193, 1.9293740,&
         &0.0,-0.4115679,-0.4939831, 0.0397986,&
         &0.0,-0.4249178,-0.8300082,-0.2121915,&
         &0.0,-0.2623001,-0.5655652,-0.1897423,&
         &0.0,-0.0647744, 0.1818555, 0.5362320,&
         &0.0, 0.0321509,-0.6495806,-0.5745220,&
         &0.0, 0.9904144, 0.5408921, 1.5293173,&
         &0.0,-0.5096514,-0.8132929, 0.2181278,spread(0.0,1,4)], [4,10])

    !     SPEHAB HOLDS CONSTANTS BY SERIES FOR P(X SPECIES ON THE PLOT)
    !     HAB.TYPE-->  DF/     GF/       WRC/      WH/      SAF/
    !     ONLY USED IN **ESNSPE.F***

  real, parameter :: ESBLKD_SPEHAB_ESTB(5,4) = reshape([real :: 0.0, -.695637, -.776415, -1.227597,-1.058980,&
         &0.0,  .436955,  .426625,  .363575,   .721468,&
         &0.0,  .677341,  .900422,  1.290210,  .900652,&
         &0.0, 2.301903, 2.602609, 3.089499, 2.156324], [5,4])

contains

  subroutine ESBLKD_FAMILY
    use VARCFG_MOD, only: CFG_VARIANTCD
    use DISPATCH_MOD, only: DISPATCH_UNBOUND
    implicit none

    select case (CFG_VARIANTCD)
    case ('AK','CI','EM','IE','KT')
      call SET_DEFAULTS(.true.)
    case ('BC','BM','CA','CR','CS','EC','LS','NC','NE','OC','ON','OP','PN','SN','SO','TT','UT','WC','WS')
      call SET_DEFAULTS(.false.)
    case default
      call DISPATCH_UNBOUND('ESBLKD_FAMILY')
    end select

  contains

    subroutine SET_DEFAULTS(FULL_ESTABLISHMENT)
      use ESRANN_MOD, only: ESS0, ESSS
      use ESCOM2_MOD, only: CHAB, CPRE, DHAB, DPRE, FHAB, FPRE, SPEHAB, XPREP
      use ESHAP_MOD, only: JOREGT
      implicit none
      logical, intent(in) :: FULL_ESTABLISHMENT

      JOREGT = ESBLKD_REPORT_UNIT
      ESS0 = ESBLKD_SEED
      ESSS = ESBLKD_RESET_SEED
      if (.not. FULL_ESTABLISHMENT) return

      ! Copy the original ESTB sections in order. STRP leaves these
      ! tables untouched, including the values present before selection.
      XPREP = ESBLKD_XPREP_ESTB
      CHAB = ESBLKD_CHAB_ESTB
      CPRE = ESBLKD_CPRE_ESTB
      DHAB = ESBLKD_DHAB_ESTB
      DPRE = ESBLKD_DPRE_ESTB
      FHAB = ESBLKD_FHAB_ESTB
      FPRE = ESBLKD_FPRE_ESTB
      SPEHAB = ESBLKD_SPEHAB_ESTB
    end subroutine SET_DEFAULTS

  end subroutine ESBLKD_FAMILY

end module ESBLKD_FAMILY_MOD
