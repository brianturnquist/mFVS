!==========================================!
!   Compute advance regeneration heights   !
!==========================================!
! CI $Id$
! CI implementation of ESADVH (SP09 + MOD14), renamed ESADVH_CI. The CI
! BINDIMPL routine binds it to the dispatcher in dispatch/esadvh_mod.f90 when
! the program is loaded; callers use the dispatcher. The bodies are unchanged.
module ESADVH_CI_MOD
  use NATIVE_EXTENTS_MOD, only: MAXSP_TABLE => MAXSP_CI
  implicit none
  private
  public :: ESADVH_CI

contains

  subroutine ESADVH_CI (EMSQR,I,HHT,DELAY,ELEV,DILATE,IHTSER,&
       &GENTIM,TRAGE)
    use ESFIXH_MOD, only: ESFIXH
    use ESCOMN_MOD, only: IPHY, IPREP, BAA, BWAF, BWB4, SLO, TIME, XCOS, XSIN, BNORML
    implicit none

    !     CALCULATES HEIGHTS OF ADVANCE TREES FOR REGENERATION MODEL

    ! Common blocks
    include 'PRGPRM.f90'

    ! Variables
    integer :: IHTSER,I,N,ITIME
    real    :: TRAGE,GENTIM,DILATE,ELEV,DELAY,HHT,EMSQR,TPHY(5,MAXSP)
    real    :: AGE,AGELN,BNORM,PN,TPRE(4,MAXSP),THAB(5,MAXSP)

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
    !    15 = CURLLEAF MOUNTAIN-MAHOGANY (MC)  CERCOCARPUS LEDIFOLIUS
    !    16 = LIMBER PINE (LM)                 PINUS FLEXILIS
    !    17 = BLACK COTTONWOOD (CW)            POPULUS BALSAMIFERA VAR. TRICHOCARPA
    !    18 = OTHER SOFTWOODS (OS)
    !    19 = OTHER HARDWOODS (OH)

    !  DATA STATEMENTS
    !     CONSTANTS FOR ADVANCE HEIGHTS BY HABITAT TYPE GROUP
    !     HAB.TYPE--> WET DFIR  DRY DFIR  GRANDFIR  WRC/WH   SAF

    data THAB(:,1:MAXSP_TABLE)/&
         &5*0.0,&
         &5*0.0,&
         &-0.00683,  0.12521, 0.16327,  0.26886,   0.0,&
         &0.0,      0.0,    0.20183,  0.31082,   0.0,&
         &5*0.0,&
         &5*0.0,&
         &5*0.0,&
         &5*0.0,&
         &5*0.0,&
         &5*0.0,&
         &5*0.0,&
         &5*0.0,&
         &5*0.0,&
         &5*0.0,&
         &5*0.0,&
         &5*0.0,&
         &5*0.0,&
         &5*0.0,&
         &5*0.0/

    !     CONSTANTS FOR ADVANCE HEIGHTS BY SITE PREP
    !     SITE PREP--> NONE      MECH      BURN      ROAD

    data TPRE(:,1:MAXSP_TABLE)/&
         &4*0.0,&
         &4*0.0,&
         &4*0.0,&
         &4*0.0,&
         &0.0,   -0.10356, -1.23036, -0.40522,&
         &4*0.0,&
         &4*0.0,&
         &4*0.0,&
         &0.0,  -0.20770, -0.12903,  0.18322,&
         &4*0.0,&
         &4*0.0,&
         &4*0.0,&
         &4*0.0,&
         &4*0.0,&
         &4*0.0,&
         &4*0.0,&
         &4*0.0,&
         &0.0,   -0.10356, -1.23036, -0.40522,&
         &4*0.0/

    !     CONSTANTS FOR ADVANCE HEIGHTS BY PHYSIOGRAPHIC POSITION
    !     PHY.POS--> BOTTOM   LOWER     MID      UPPER   RIDGE

    data TPHY(:,1:MAXSP_TABLE)/&
         &5*0.0,&
         &5*0.0,&
         &0.04770, 0.41224, 0.25028, 0.23537,  0.0,&
         &5*0.0,&
         &5*0.0,&
         &0.32413, 0.39404, 0.25123, 0.23419,  0.0,&
         &-0.28223,-0.99702,-0.47684,-0.20872,  0.0,&
         &5*0.0,&
         &5*0.0,&
         &-0.18689, 0.27119, 0.70375, 0.65555,  0.0 ,&
         &5*0.0,&
         &5*0.0,&
         &5*0.0,&
         &5*0.0,&
         &5*0.0,&
         &5*0.0,&
         &5*0.0,&
         &5*0.0,&
         &5*0.0/

    N = INT(DELAY+0.5)
    if (N.gt.2) N = 1
    DELAY = real(N)
    TRAGE = 3.0-DELAY
    AGE = 3.0-DELAY-GENTIM
    if (AGE.lt.1.0) AGE = 1.0
    AGELN = ALOG(AGE)
    ITIME = INT(TIME+0.5)
    BNORM = BNORML(ITIME)

    select case(I)

       !  HEIGHT OF TALLEST ADV. WWP. 6JAN88 CARLSON

    case(1)
       PN = 0.05585 +0.84765*AGELN -0.003824*BAA -0.02835*ELEV&
            &-0.79565*XCOS +0.39278*XSIN -0.68673*SLO
       HHT = EXP(PN +EMSQR*DILATE*BNORM*0.51878)

       !  HEIGHT OF TALLEST ADV. WESTERN LARCH.

    case(2)
       PN = -1.80559 +1.24136*AGELN
       HHT = EXP(PN +EMSQR*DILATE*BNORM*0.54325)

       !  HEIGHT OF TALLEST ADV. D-FIR. 8JAN88 CARLSON

    case(3)
       PN = -1.15433 +1.09480*AGELN +TPHY(IPHY,3) +THAB(IHTSER,3)&
            &-0.04804*ELEV +0.0004225*ELEV*ELEV
       HHT = EXP(PN +EMSQR*DILATE*BNORM*0.63678)

       !  HEIGHT OF TALLEST ADV. GRAND FIR. 6JAN88 CARLSON

    case(4)
       PN = -1.96040 +1.02403*AGELN -0.00233*BAA +THAB(IHTSER,3)&
            &+0.04315*XCOS +0.13456*XSIN -0.21468*SLO&
            &-0.05224*BWB4 -0.01898*BWAF
       HHT = EXP(PN +EMSQR*DILATE*BNORM*0.61195)

       !  HEIGHT OF TALLEST ADV. W HEMLOCK. 7JAN88 CARLSON

    case(5)
       PN = -0.43269 +0.77433*AGELN -0.00378*BAA +TPRE(IPREP,5)
       HHT = EXP(PN +EMSQR*DILATE*BNORM*0.54794)

       !  HEIGHT OF TALLEST ADV. WRC. 7JAN88 CARLSON

    case(6)
       PN = 2.11552 +0.71766*AGELN +TPHY(IPHY,6) -0.17259*ELEV&
            &+0.12506*XCOS +0.63747*XSIN -0.35258*SLO +0.0022033*ELEV*ELEV
       HHT = EXP(PN +EMSQR*DILATE*BNORM*0.62044)

       !  HEIGHT OF TALLEST ADV. LPP. 7JAN88 CARLSON

    case(7)
       PN = -0.59267 +0.88997*AGELN +TPHY(IPHY,7) +0.79158*XCOS&
            &+0.49060*XSIN +0.49071*SLO
       HHT = EXP(PN +EMSQR*DILATE*BNORM*0.68842)

       !  HEIGHT OF TALLEST ADV. E. SPRUCE. 7JAN88 CARLSON

    case(8)
       PN = -2.19638 +1.12147*AGELN -0.002270*BAA
       HHT = EXP(PN +EMSQR*DILATE*BNORM*0.59475)

       !  HEIGHT OF TALLEST ADV. SAF.  6JAN88 CARLSON

    case(9)
       PN = -1.69509 +0.87242*AGELN -0.001107*BAA +TPRE(IPREP,9)&
            &-0.06402*BWB4 +0.02299*BWAF -0.01189*XCOS +0.15379*XSIN&
            &+0.44637*SLO
       HHT = EXP(PN +EMSQR*DILATE*BNORM*0.59957)

       !  HEIGHT OF TALLEST ADV. PONDEROSA PINE.  7JAN88 CARLSON

    case(10)
       PN = -6.33095 +0.79936*AGELN +TPHY(IPHY,10) +0.06347*BWAF&
            &+0.19305*ELEV -0.0020058*ELEV*ELEV
       HHT = EXP(PN +EMSQR*DILATE*BNORM*0.53813)

       !  HEIGHT OF TALLEST ADV. WHITEBARK PINE, PACIFIC YEW, QUAKING ASPEN,
       !  WESTERN JUNIPER, CURLLEAF MOUNTAIN-MAHOGANY, LIMBER PINE, BLACK
       !  COTTONWOOD AND OTHER HARDWOODS: FIXED VALUES SHARED WITH ESSUBH
       !  (SEE ESFIXH).

    case(11:17,19)
       call ESFIXH (I,PN,HHT)

       !  HEIGHT OF TALLEST ADV. OTHER SOFTWOODS (USES WH EQUATION).

    case(18)
       PN = -0.43269 +0.77433*AGELN -0.00378*BAA +TPRE(IPREP,11)
       HHT = EXP(PN +EMSQR*DILATE*BNORM*0.54794)

    end select

    return
  end subroutine ESADVH_CI

end module ESADVH_CI_MOD
