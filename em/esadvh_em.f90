!==========================================!
!   Compute advance regeneration heights   !
!==========================================!
! EM $Id$
! EM implementation of ESADVH (SP09 + MOD14), renamed ESADVH_EM. The EM
! BINDIMPL routine binds it to the dispatcher in dispatch/esadvh_mod.f90 when
! the program is loaded; callers use the dispatcher. The bodies are unchanged.
module ESADVH_EM_MOD
  use NATIVE_EXTENTS_MOD, only: MAXSP_TABLE => MAXSP_EM
  implicit none
  private
  public :: ESADVH_EM

contains

  subroutine ESADVH_EM (EMSQR,I,HHT,DELAY,ELEV,DILATE,IHTSER,&
       &GENTIM,TRAGE)
    use ESCOMN_MOD, only: IPHY, IPREP, BAA, BWAF, BWB4, SLO, TIME, XCOS, XSIN, BNORML
    implicit none

    !     CALCULATES HEIGHTS OF ADVANCED TREES FOR REGENERATION MODEL

    ! Common blocks
    include 'PRGPRM.f90'

    ! Variables
    real    :: THAB(5,MAXSP),TPRE(4,MAXSP),TPHY(5,MAXSP)
    real    :: TRAGE,GENTIM,DILATE,ELEV,DELAY,HHT,EMSQR
    real    :: AGE,AGELN,BNORM,PN
    integer :: IHTSER,I,ITIME,N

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

    !     CONSTANTS FOR ADVANCED HEIGHTS BY HABITAT TYPE GROUP
    !     HAB.TYPE--> WET DFIR  DRY DFIR  GRANDFIR  WRC/WH   SAF

    data THAB(:,1:MAXSP_TABLE)/ 5*0.0,&
         &5*0.0,&
         &-0.00683,  0.12521, 0.16327,  0.26886,   0.0,&
         &5*0.0,&
         &5*0.0,&
         &5*0.0,&
         &5*0.0,&
         &5*0.0,&
         &5*0.0,&
         &5*0.0,&
         &5*0.0,&
         &40*0.0/

    !     CONSTANTS FOR ADVANCED HEIGHTS BY SITE PREP
    !     SITE PREP--> NONE      MECH      BURN      ROAD

    data TPRE(:,1:MAXSP_TABLE)/ 4*0.0,&
         &4*0.0,&
         &4*0.0,&
         &4*0.0,&
         &0.0,  -0.20770, -0.12903,  0.18322,&
         &4*0.0,&
         &4*0.0,&
         &4*0.0,&
         &0.0,  -0.20770, -0.12903,  0.18322,&
         &4*0.0,&
         &4*0.0,&
         &4*0.0,&
         &4*0.0,&
         &16*0.0,&
         &0.0,  -0.10356, -1.23036, -0.40522,&
         &4*0.0/

    !     CONSTANTS FOR ADVANCED HEIGHTS BY PHYSIOGRAPHIC POSITION
    !     PHY.POS--> BOTTOM   LOWER     MID      UPPER   RIDGE

    data TPHY(:,1:MAXSP_TABLE)/ 5*0.0,&
         &5*0.0,&
         &0.04770, 0.41224, 0.25028, 0.23537,  0.0,&
         &5*0.0,&
         &5*0.0,&
         &5*0.0,&
         &-0.28223,-0.99702,-0.47684,-0.20872,  0.0,&
         &5*0.0,&
         &5*0.0,&
         &-0.18689, 0.27119, 0.70375, 0.65555,  0.0 ,&
         &5*0.0,&
         &40*0.0/
    N = INT(DELAY+0.5)
    if (N.gt.2) N = 1
    DELAY = real(N)
    TRAGE = 3.0-DELAY
    AGE = 3.0-DELAY-GENTIM
    if (AGE.lt.1.0) AGE = 1.0
    AGELN = ALOG(AGE)
    ITIME = INT(TIME+0.5)
    BNORM = BNORML(ITIME)
    go to (10,20,30,40,50,60,70,80,90,100,110,&
         &120,130,140,150,160,170,180,190),I

    !     HEIGHT OF TALLEST ADV WHITEBARK PINE (USE NI WP)

    10 continue
    PN = 0.05585 +0.84765*AGELN -0.003824*BAA -0.02835*ELEV&
         &-0.79565*XCOS +0.39278*XSIN -0.68673*SLO
    HHT = EXP(PN +EMSQR*DILATE*BNORM*0.51878)
    go to 300

    !     HEIGHT OF TALLEST ADV WESTERN LARCH (USE NI WL)

    20 continue
    PN = -1.80559 +1.24136*AGELN
    HHT = EXP(PN +EMSQR*DILATE*BNORM*0.54325)
    go to 300

    !     HEIGHT OF TALLEST ADV DOUGLAS-FIR (USE NI DF)

    30 continue
    PN = -1.15433 +1.09480*AGELN +TPHY(IPHY,3) +THAB(IHTSER,3)&
         &-0.04804*ELEV +0.0004225*ELEV*ELEV
    HHT = EXP(PN +EMSQR*DILATE*BNORM*0.63678)
    go to 300

    !     HEIGHT OF TALLEST ADV LIMBER PINE (USE IE LM)

    40 continue
    PN = 0.
    HHT = 5.
    go to 300

    !     HEIGHT OF TALLEST SUBALPINE LARCH (USE IE AF)

    50 continue
    PN = -1.69509 +0.87242*AGELN -0.001107*BAA +TPRE(IPREP,5)&
         &-0.06402*BWB4 +0.02299*BWAF -0.01189*XCOS +0.15379*XSIN&
         &+0.44637*SLO
    HHT = EXP(PN +EMSQR*DILATE*BNORM*0.59957)
    go to 300

    !     HEIGHT OF TALLEST ADV ROCKY MTN JUNIPER (USE IE JU)

    60 continue
    PN = 0.
    HHT = 5.
    go to 300

    !     HEIGHT OF TALLEST ADV LODGEPOLE PINE (USE NI LP)

    70 continue
    PN = -0.59267 +0.88997*AGELN +TPHY(IPHY,7) +0.79158*XCOS&
         &+0.49060*XSIN +0.49071*SLO
    HHT = EXP(PN +EMSQR*DILATE*BNORM*0.68842)
    go to 300

    !     HEIGHT OF TALLEST ADV ENGELMANN SPRUCE (USE NI ES)

    80 continue
    PN = -2.19638 +1.12147*AGELN -0.002270*BAA
    HHT = EXP(PN +EMSQR*DILATE*BNORM*0.59475)
    go to 300

    !     HEIGHT OF TALLEST ADV SUBALPINE FIR (USE NI AF)

    90 continue
    PN = -1.69509 +0.87242*AGELN -0.001107*BAA +TPRE(IPREP,9)&
         &-0.06402*BWB4 +0.02299*BWAF -0.01189*XCOS +0.15379*XSIN&
         &+0.44637*SLO
    HHT = EXP(PN +EMSQR*DILATE*BNORM*0.59957)
    go to 300

    !     HEIGHT OF TALLEST ADV PONDEROSA PINE (USE NI PP)

    100 continue
    PN = -6.33095 +0.79936*AGELN +TPHY(IPHY,10) +0.06347*BWAF&
         &+0.19305*ELEV -0.0020058*ELEV*ELEV
    HHT = EXP(PN +EMSQR*DILATE*BNORM*0.53813)
    go to 300

    !     HEIGHT OF TALLEST ADV GREEN ASH (USE IE CO)

    110 continue
    PN = 0.
    HHT = 5.
    go to 300

    !     HEIGHT OF TALLEST ADV QUAKING ASPEN (USE IE AS)

    120 continue
    PN = 0.
    HHT = 5.
    go to 300

    !     HEIGHT OF TALLEST ADV BLACK COTTONWOOD (USE IE CO)

    130 continue
    PN = 0.0
    HHT = 0.5
    go to 300

    !     HEIGHT OF TALLEST ADV BALSAM POPLAR (USE IE CO)

    140 continue
    PN = 0.
    HHT = 5.
    go to 300

    !     HEIGHT OF TALLEST ADV PLAINS COTTONWOOD (USE IE CO)

    150 continue
    PN = 0.0
    HHT = 0.5
    go to 300

    !     HEIGHT OF TALLEST ADV NARROWLEAF COTTONWOOD (USE IE CO)

    160 continue
    PN = 0.0
    HHT = 0.5
    go to 300

    !     HEIGHT OF TALLEST ADV PAPER BIRCH (USE IE PB)

    170 continue
    PN = 0.0
    HHT = 0.5
    go to 300

    !     HEIGHT OF TALLEST ADV OTHER SOFTWOODS (USE NI OT)

    180 continue
    PN = -0.43269 +0.77433*AGELN -0.00378*BAA +TPRE(IPREP,18)
    HHT = EXP(PN +EMSQR*DILATE*BNORM*0.54794)
    go to 300

    !     HEIGHT OF TALLEST ADV OTHER HARDWOODS (USE IE CO)

    190 continue
    PN = 0.0
    HHT = 5.0

    300 continue
    return
  end subroutine ESADVH_EM

end module ESADVH_EM_MOD
