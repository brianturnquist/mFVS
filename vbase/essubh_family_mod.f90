!=================================================!
!   Compute subsequent and planted tree heights   !
!=================================================!
! Provenance (USFS FVS c2105365):
!   ESSUBH_BM bm/essubh.f BM
!   ESSUBH_CR cr/essubh.f CR
!   ESSUBH_CS cs/essubh.f CS
!   ESSUBH_EC ec/essubh.f EC
!   ESSUBH_KT estb/essubh.f KT
!   ESSUBH_IE ie/essubh.f IE
!   ESSUBH_LS ls/essubh.f LS
!   ESSUBH_NC nc/essubh.f NC
!   ESSUBH_NE ne/essubh.f NE
!   ESSUBH_STRP strp/essubh.f BC, ON
!   ESSUBH_TT tt/essubh.f TT
!   ESSUBH_UT ut/essubh.f UT
module ESSUBH_FAMILY_MOD
  use NATIVE_EXTENTS_MOD, only: MAXSP_CR, MAXSP_CS, MAXSP_IE, MAXSP_KT, MAXSP_LS, &
       &MAXSP_NC, MAXSP_NE, MAXSP_TT, MAXSP_UT
  implicit none
  private
  public :: ESSUBH_FAMILY, ESSUBH_SITE_FAMILY

  integer, parameter :: FIXED_HEIGHT = 1, PONDEROSA_HEIGHT = 2, HABITAT_HEIGHT = 3, &
       &DIAMETER_GROWTH = 4, SITE_GROWTH = 5, ONE_FOOT = 6

  real, parameter :: NO_HEIGHT(0) = [real :: ]
  integer, parameter :: NO_EQUATIONS(0) = [integer :: ]

  ! CR fixed subsequent heights (feet) in native species order.
  real, parameter :: HEIGHT_CR(MAXSP_CR) = [&
       &0.75, 1.0, 2.0, 2.0, 2.0, 0.5, 1.5, 3.0, 0.5, 0.5, 3.0, .5, 3.0, 1.0, 1.0, 0.5, 2.0, 1.5,&
       &1.0, 5.0, 10.0, 10.0, 5.0, 5.0, 5.0, 5.0, 5.0, 5.0, 0.5, 0.5, 0.5, 0.5, .5, .5, .5, 3.0,&
       &1.0, 5.0]

  ! NC fixed subsequent heights (feet) in native species order.
  real, parameter :: HEIGHT_NC(MAXSP_NC) = [&
       &1.0, 1.0, 1.0, 1.0, 7.0, 1.0, 7.0, 7.0, 1.0, 0.8, 7.0, 2.0]

  ! TT fixed subsequent heights (feet) in native species order.
  real, parameter :: HEIGHT_TT(MAXSP_TT) = [&
       &1.0, 0.5, 2.0, 0.5, 1.5, 5.0, 3.0, 1.5, 0.75, 0.0, 0.5, 0.5, 1.0, 5.0, 10.0, 1.0, 1.0, 10.0]

  ! UT fixed subsequent heights (feet) in native species order.
  real, parameter :: HEIGHT_UT(MAXSP_UT) = [&
       &1.0, 0.5, 2.0, 2.0, 1.0, 5.0, 3.0, 1.5, 0.75, 3.0, 0.5, 0.5, 5.0, 0.5, 0.5, 0.5, 0.5, 10.0,&
       &10.0, 1.0, 1.0, 10.0, 1.0, 5.0]

  ! CS Carmean reference ages in native species order.
  integer, parameter :: REFERENCE_AGE_CS(MAXSP_CS) = [&
         &10,   10,   10,   15,   20,   10,    5,   20,   20,   25,&
         &25,   25,   25,   20,   20,   20,   20,   20,   20,   20,&
         &20,   10,   20,   20,   20,   35,   20,   15,   20,   10,&
         &15,   20,   20,   20,   10,   20,   20,   20,   20,   20,&
         &20,   20,   20,   20,   20,   35,   10,   20,   10,   10,&
         &10,   10,   10,   30,   10,   30,   10,   10,   10,   10,&
         &20,   10,   35,   30,   10,   10,   20,   10,   10,   20,&
         &20,   10,   10,   20,   20,   20,   10,   20,   20,   20,&
         &20,   10,   10,   10,   10,   10,   10,   10,   10,   20,&
         &10,   20,   25,   20,   10,   10]

  ! LS Carmean reference ages in native species order.
  integer, parameter :: REFERENCE_AGE_LS(MAXSP_LS) = [&
         &20,   15,   20,   20,    5,   15,   15,   20,   20,   10,&
         &20,   20,   10,   10,   20,   35,   15,   15,   20,   20,&
         &20,   20,   20,   20,   20,   20,   20,   20,   20,   10,&
         &30,   10,   10,   20,   10,   10,   20,   20,   20,   20,&
         &20,   20,   20,   20,   20,   20,   10,   10,   10,   10,&
         &10,   10,   10,   20,   10,   10,   10,   10,   25,   20,&
         &10,   10,   10,   10,   10,   10,   10,   10]

  ! NE Carmean reference ages in native species order.
  integer, parameter :: REFERENCE_AGE_NE(MAXSP_NE) = [&
         &20,   10,   15,   20,   15,   20,   20,   20,    5,   20,&
         &15,   20,   20,   10,   20,   20,   20,   20,   20,   10,&
         &10,   15,   20,   15,   10,   20,   20,   20,   20,   20,&
         &20,   20,   20,   20,   20,   20,   20,   20,   20,   20,&
         &20,   20,   20,   35,   35,   20,   10,   20,   20,   20,&
         &10,   20,   15,   20,   10,   10,   10,   10,   10,   10,&
         &10,   30,   10,   10,   30,   30,   20,   10,   10,   20,&
         &10,   10,   10,   20,   10,   10,   10,   20,   20,   10,&
         &25,   25,   10,   25,   25,   10,   10,   20,   10,   10,&
         &10,   10,   20,   20,   20,   20,   20,   10,   10,   10,&
         &10,   10,   10,   10,   10,   10,   10,   10]

  ! Habitat groups (UHAB), site preparation (UPRE) and physiographic
  ! position (UPHY) for the Inland Empire establishment equations.
  ! Column order follows the original species-independent equation
  ! numbers. The native map selects the supplied row.
  real, parameter :: UHAB_IE(5,MAXSP_IE) = reshape([real :: &
       &0.0,       0.0,      0.0,      0.0,    0.0,&
         &-0.01541, -0.03814,  0.11409,  0.35334,  0.0,&
         &-0.21858, -0.03354,  0.22756,  0.51988,  0.0,&
         &0.0,      0.0,      0.0,      0.0,     0.0,&
         &0.0,      0.0,      0.0,      0.0,     0.0,&
         &0.0,      0.0,      0.0,      0.0,     0.0,&
         &-0.29969, -0.15449,  0.04545, -0.00601,  0.0,&
         &0.0,      0.0,    0.18740,  0.26511,   0.0,&
         &0.0,      0.0,      0.0,      0.0,     0.0,&
         &-0.02287, -0.14710,  0.19278,  0.13817,  0.0,&
         &0.0,      0.0,      0.0,      0.0,     0.0,&
         &-0.01541, -0.03814,  0.11409,  0.35334,  0.0,&
         &spread(0.0,1,55)], [5,MAXSP_IE])

  real, parameter :: UPRE_IE(4,MAXSP_IE) = reshape([real :: &
       &0.0,      0.0,       0.0,      0.0,&
         &0.0,  -0.11310,  -0.06246,  0.009632,&
         &0.0,   0.06961,   0.19508,  0.17952,&
         &0.0,  -0.08010,   0.01032, -0.05975,&
         &0.0,      0.0,       0.0,     0.0,&
         &0.0,  -0.41961,  -0.22326,  0.15608,&
         &0.0,   0.11502,   0.02486,  0.13080,&
         &0.0,   0.10587,   0.27072,  0.16240,&
         &0.0,     0.0,       0.0,      0.0,&
         &0.0,   0.20729,   0.18491,  0.11864 ,&
         &0.0,      0.0,       0.0,     0.0,&
         &0.0,  -0.11310,  -0.06246,  0.009632,&
         &spread(0.0,1,44)], [4,MAXSP_IE])

  real, parameter :: UPHY_IE(5,MAXSP_IE) = reshape([real :: &
       &-0.18731, -0.48682, -0.32160, -0.16113, 0.0,&
         &0.0,       0.0,       0.0,     0.0,   0.0,&
         &-0.27801, -0.20433, -0.12317, -0.26736, 0.0,&
         &-0.06976, -0.16483, -0.10900, -0.15873, 0.0,&
         &0.0,       0.0,       0.0,     0.0,   0.0,&
         &0.0,      0.0,      0.0,      0.0,    0.0,&
         &0.32401,  0.14743,  0.22165,  0.24559, 0.0,&
         &0.41120,  0.01164,  0.22217,  0.15834, 0.0,&
         &0.0,       0.0,      0.0,      0.0,   0.0,&
         &0.0,       0.0,      0.0,      0.0,   0.0,&
         &0.0,       0.0,      0.0,      0.0,   0.0,&
         &spread(0.0,1,60)], [5,MAXSP_IE])

  ! IE equation numbers in native species order.
  integer, parameter :: EQUATION_IE(MAXSP_IE) = [&
       &1, 2, 3, 4, 5, 6, 7, 8, 9, 10, 11, 2, 12, 9, 12, 12, 12, 12, 12, 12, 12, 12, 11]

  real, parameter :: UHAB_KT(5,MAXSP_KT) = reshape([real :: &
       &0.0,       0.0,      0.0,      0.0,    0.0,&
         &-0.01541, -0.03814,  0.11409,  0.35334,  0.0,&
         &-0.21858, -0.03354,  0.22756,  0.51988,  0.0,&
         &0.0,      0.0,      0.0,      0.0,     0.0,&
         &0.0,      0.0,      0.0,      0.0,     0.0,&
         &0.0,      0.0,      0.0,      0.0,     0.0,&
         &-0.29969, -0.15449,  0.04545, -0.00601,  0.0,&
         &0.0,      0.0,    0.18740,  0.26511,   0.0,&
         &0.0,      0.0,      0.0,      0.0,     0.0,&
         &-0.02287, -0.14710,  0.19278,  0.13817,  0.0,&
         &0.0,      0.0,      0.0,      0.0,     0.0], [5,MAXSP_KT])

  real, parameter :: UPRE_KT(4,MAXSP_KT) = reshape([real :: &
       &0.0,      0.0,       0.0,      0.0,&
         &0.0,  -0.11310,  -0.06246,  0.009632,&
         &0.0,   0.06961,   0.19508,  0.17952,&
         &0.0,  -0.08010,   0.01032, -0.05975,&
         &0.0,      0.0,       0.0,     0.0,&
         &0.0,  -0.41961,  -0.22326,  0.15608,&
         &0.0,   0.11502,   0.02486,  0.13080,&
         &0.0,   0.10587,   0.27072,  0.16240,&
         &0.0,     0.0,       0.0,      0.0,&
         &0.0,   0.20729,   0.18491,  0.11864 ,&
         &0.0,      0.0,       0.0,     0.0], [4,MAXSP_KT])

  real, parameter :: UPHY_KT(5,MAXSP_KT) = reshape([real :: &
       &-0.18731, -0.48682, -0.32160, -0.16113, 0.0,&
         &0.0,       0.0,       0.0,     0.0,   0.0,&
         &-0.27801, -0.20433, -0.12317, -0.26736, 0.0,&
         &-0.06976, -0.16483, -0.10900, -0.15873, 0.0,&
         &0.0,       0.0,       0.0,     0.0,   0.0,&
         &0.0,      0.0,      0.0,      0.0,    0.0,&
         &0.32401,  0.14743,  0.22165,  0.24559, 0.0,&
         &0.41120,  0.01164,  0.22217,  0.15834, 0.0,&
         &0.0,       0.0,      0.0,      0.0,   0.0,&
         &0.0,       0.0,      0.0,      0.0,   0.0 ,&
         &0.0,       0.0,       0.0,     0.0,   0.0], [5,MAXSP_KT])

  ! KT equation numbers in native species order.
  integer, parameter :: EQUATION_KT(MAXSP_KT) = [&
       &1, 2, 3, 4, 5, 6, 7, 8, 9, 10, 11]

  real, parameter :: UPRE_TT(4) = [0.0,   0.20729,   0.18491,  0.11864]

  real, parameter :: NO_HABITAT(0,0) = reshape([real :: ], [0,0])

contains

  subroutine ESSUBH_FAMILY(I,HHT,EMSQR,DILATE,DELAY,ELEV,IHTSER,GENTIM,TRAGE)
    use VARCFG_MOD, only: CFG_VARIANTCD
    use DISPATCH_MOD, only: DISPATCH_UNBOUND
    implicit none

    integer :: I,IHTSER
    real    :: HHT,EMSQR,DILATE,DELAY,ELEV,GENTIM,TRAGE

    select case (CFG_VARIANTCD)
    case ('BM')
       call SUBSEQUENT_HEIGHT(I,HHT,EMSQR,DILATE,DELAY,ELEV,IHTSER,GENTIM,TRAGE,&
            &DIAMETER_GROWTH,NO_HEIGHT,NO_EQUATIONS,NO_HABITAT,NO_HABITAT,NO_HABITAT)
    case ('BC','ON')
       call SUBSEQUENT_HEIGHT(I,HHT,EMSQR,DILATE,DELAY,ELEV,IHTSER,GENTIM,TRAGE,&
            &ONE_FOOT,NO_HEIGHT,NO_EQUATIONS,NO_HABITAT,NO_HABITAT,NO_HABITAT)
    case ('CR')
       call SUBSEQUENT_HEIGHT(I,HHT,EMSQR,DILATE,DELAY,ELEV,IHTSER,GENTIM,TRAGE,&
            &FIXED_HEIGHT,HEIGHT_CR,NO_EQUATIONS,NO_HABITAT,NO_HABITAT,NO_HABITAT)
    case ('EC')
       call SUBSEQUENT_HEIGHT(I,HHT,EMSQR,DILATE,DELAY,ELEV,IHTSER,GENTIM,TRAGE,&
            &SITE_GROWTH,NO_HEIGHT,NO_EQUATIONS,NO_HABITAT,NO_HABITAT,NO_HABITAT)
    case ('IE')
       call SUBSEQUENT_HEIGHT(I,HHT,EMSQR,DILATE,DELAY,ELEV,IHTSER,GENTIM,TRAGE,&
            &HABITAT_HEIGHT,NO_HEIGHT,EQUATION_IE,UHAB_IE,UPRE_IE,UPHY_IE)
    case ('KT')
       call SUBSEQUENT_HEIGHT(I,HHT,EMSQR,DILATE,DELAY,ELEV,IHTSER,GENTIM,TRAGE,&
            &HABITAT_HEIGHT,NO_HEIGHT,EQUATION_KT,UHAB_KT,UPRE_KT,UPHY_KT)
    case ('NC')
       call SUBSEQUENT_HEIGHT(I,HHT,EMSQR,DILATE,DELAY,ELEV,IHTSER,GENTIM,TRAGE,&
            &FIXED_HEIGHT,HEIGHT_NC,NO_EQUATIONS,NO_HABITAT,NO_HABITAT,NO_HABITAT)
    case ('TT')
       call SUBSEQUENT_HEIGHT(I,HHT,EMSQR,DILATE,DELAY,ELEV,IHTSER,GENTIM,TRAGE,&
            &PONDEROSA_HEIGHT,HEIGHT_TT,NO_EQUATIONS,NO_HABITAT,NO_HABITAT,NO_HABITAT)
    case ('UT')
       call SUBSEQUENT_HEIGHT(I,HHT,EMSQR,DILATE,DELAY,ELEV,IHTSER,GENTIM,TRAGE,&
            &FIXED_HEIGHT,HEIGHT_UT,NO_EQUATIONS,NO_HABITAT,NO_HABITAT,NO_HABITAT)
    case default
       call DISPATCH_UNBOUND('ESSUBH_FAMILY')
    end select
  end subroutine ESSUBH_FAMILY

  subroutine SUBSEQUENT_HEIGHT(I,HHT,EMSQR,DILATE,DELAY,ELEV,IHTSER,GENTIM,TRAGE,&
       &FORM,HEIGHT,EQUATION,UHAB,UPRE,UPHY)
    use SMHTGF_MOD, only: SMHTGF
    use DBCHK_MOD, only: DBCHK
    use ESFIXH_MOD, only: ESFIXH
    use ESCOMN_MOD, only: IPHY, IPREP, BAA, BWAF, BWB4, SLO, TIME, XCOS, XSIN, BNORML
    use CONTRL_MOD, only: ICYC, JOSTND
    implicit none

    integer :: I,IHTSER
    real    :: HHT,EMSQR,DILATE,DELAY,ELEV,GENTIM,TRAGE
    integer, intent(in) :: FORM,EQUATION(:)
    real, intent(in) :: HEIGHT(:),UHAB(:,:),UPRE(:,:),UPHY(:,:)
    integer :: IAGE,MODEL,N,ITIME,MODE0
    real    :: AGE,AGELN,BNORM,PN,H
    logical :: DEBUG,SIMULATE_HEIGHT

    SIMULATE_HEIGHT = FORM.eq.DIAMETER_GROWTH.or.FORM.eq.SITE_GROWTH
    if (SIMULATE_HEIGHT) then
       call DBCHK(DEBUG,'ESSUBH',6,ICYC)
       if (DEBUG) write(JOSTND,*)' ENTERING ESSUBH - ICYC, TRAGE= ',ICYC,TRAGE
    end if

    ! Round the establishment delay and cap it at the end of the cycle.
    N = INT(DELAY+0.5)
    if (N.lt.-3) N = -3
    DELAY = FLOAT(N)
    ITIME = INT(TIME+0.5)
    if (N.gt.ITIME) DELAY = TIME

    ! The habitat equations use different ages for the normal deviate
    ! and the height estimate. The TT ponderosa equation uses tree age
    ! for both. Keep the operation order and the minimum ages.
    select case (FORM)
    case (HABITAT_HEIGHT)
       AGE = TIME-DELAY-GENTIM
       IAGE = INT(AGE+0.5)
       if (IAGE.lt.1) IAGE = 1
       AGE = AGE+TRAGE
       if (AGE.lt.1.0) AGE = 1.0
       AGELN = ALOG(AGE)
       BNORM = BNORML(IAGE)
    case default
       AGE = TIME-DELAY-GENTIM+TRAGE
       if (AGE.lt.1.0) AGE = 1.0
       if (FORM.eq.PONDEROSA_HEIGHT) then
          IAGE = INT(AGE+0.5)
          AGELN = ALOG(AGE)
          BNORM = BNORML(IAGE)
       end if
    end select
    TRAGE = TIME-DELAY

    select case (FORM)
    case (FIXED_HEIGHT)
       if (I.ge.1.and.I.le.size(HEIGHT)) HHT = HEIGHT(I)
    case (PONDEROSA_HEIGHT)
       if (I.eq.10) then
          ! Use the original PSME/CARU and associated habitat constant.
          PN = -1.99480 +1.53946*AGELN -0.00402*BAA -0.14710&
               &+UPRE_TT(IPREP) -0.01155*ELEV
          HHT = EXP(PN +EMSQR*DILATE*BNORM*0.49076)
       else if (I.ge.1.and.I.le.size(HEIGHT)) then
          HHT = HEIGHT(I)
       end if
    case (ONE_FOOT)
       ! All STRP species fell through to the same one-foot assignment.
       HHT = 1.0
    case (DIAMETER_GROWTH)
       call SMHTGF(I,HHT,H,0,AGE,ICYC,JOSTND,DEBUG)
    case (SITE_GROWTH)
       MODE0 = 0
       call SMHTGF(MODE0,ICYC,I,H,AGE,HHT,JOSTND,DEBUG)
    case (HABITAT_HEIGHT)
       ! A species outside the original computed branch list fell through
       ! to its first equation.
       MODEL = 1
       if (I.ge.1.and.I.le.size(EQUATION)) MODEL = EQUATION(I)
       select case (MODEL)
       !     HT OF TALLEST SUBS. WWP. 6JAN88 CARLSON
       case (1)
          PN = -1.51302 +1.24537*AGELN -0.003052*BAA +UPHY(IPHY,1)
          HHT = EXP(PN +EMSQR*DILATE*BNORM*0.46010)
       !     HEIGHT OF TALLEST SUBSEQUENT WESTERN LARCH. 7JAN88 CARLSON
       case (2)
          PN = -1.36257 +1.21548*AGELN -0.003797*BAA +UHAB(IHTSER,2)&
               &+UPRE(IPREP,2)
          HHT = EXP(PN +EMSQR*DILATE*BNORM*0.52668)
       !     HT OF TALLEST SUBS. D-FIR. 8JAN88 CARLSON
       case (3)
          PN = -2.16416 +1.28151*AGELN -0.0031363*BAA +UHAB(IHTSER,3)&
               &+UPRE(IPREP,3) +UPHY(IPHY,3) -0.09626*XCOS&
               &-0.23946*XSIN -0.14589*SLO
          HHT = EXP(PN +EMSQR*DILATE*BNORM*0.55942)
       !     HT OF TALLEST SUBS. GRAND FIR. 6JAN88 CARLSON
       case (4)
          PN = -2.62001 +1.19408*AGELN -0.0035489*BAA +UPRE(IPREP,4)&
               &+UPHY(IPHY,4) +0.01871*XCOS +0.09002*XSIN -0.37365*SLO&
               &+0.05070*ELEV -0.000736*ELEV*ELEV
          HHT = EXP(PN +EMSQR*DILATE*BNORM*0.52958)
       !     HT OF TALLEST SUBS. W. HEMLOCK. 7JAN88 CARLSON
       case (5)
          PN = -2.42379 +1.52366*AGELN -0.003256*BAA
          HHT = EXP(PN +EMSQR*DILATE*BNORM*0.54116)
       !     HT OF TALLEST SUB. W.CEDAR.
       case (6)
          PN = -0.89895 +1.08584*AGELN -0.00205*BAA +UPRE(IPREP,6)&
               &-0.01594*ELEV
          HHT = EXP(PN +EMSQR*DILATE*BNORM*0.56107)
       !     HT OF TALLEST SUBS. LPP. 7JAN88 CARLSON
       case (7)
          PN = -0.27105 +1.32027*AGELN -0.008208*BAA +UPRE(IPREP,7)&
               &+UPHY(IPHY,7) +UHAB(IHTSER,7) -0.15385*XCOS +0.04156*XSIN&
               &-0.49186*SLO -0.04744*ELEV +0.0003511*ELEV*ELEV&
               &+0.01105*BWAF +0.02588*BWB4
          HHT = EXP(PN +EMSQR*DILATE*BNORM*0.47557)
       !     HT OF TALLEST SUBS. E. SPRUCE. 7JAN88 CARLSON
       case (8)
          PN = -2.93213 +1.43503*AGELN -0.002504*BAA +UPRE(IPREP,8)&
               &+UPHY(IPHY,8) +UHAB(IHTSER,8)
          HHT = EXP(PN +EMSQR*DILATE*BNORM*0.48951)
       !     HT OF TALLEST SUBS. SAF.  6JAN88 CARLSON
       case (9)
          PN = -2.06377 +1.18184*AGELN -0.0044465*BAA +0.06615*XCOS&
               &+0.03085*XSIN -0.37402*SLO
          HHT = EXP(PN +EMSQR*DILATE*BNORM*0.56740)
       !     HEIGHT OF TALLEST SUBSEQUENT PONDEROSA PINE.
       case (10)
          PN = -1.99480 +1.53946*AGELN -0.00402*BAA +UHAB(IHTSER,10)&
               &+UPRE(IPREP,10) -0.01155*ELEV
          HHT = EXP(PN +EMSQR*DILATE*BNORM*0.49076)
       case (11)
          !     HT OF TALLEST SUBS. M. HEMLOCK (USES WH EQUATION).
          PN = -2.42379 +1.52366*AGELN -0.003256*BAA
          HHT = EXP(PN +EMSQR*DILATE*BNORM*0.54116)
       case (12)
          call ESFIXH(I,PN,HHT)
       end select
    end select
    if (SIMULATE_HEIGHT) then
       if (DEBUG) then
          write(JOSTND,*)' LEAVE ESSUBH -ICYC,I,AGE,TRAGE,TIME,DELAY,HHT= ',&
               &ICYC,I,AGE,TRAGE,TIME,DELAY,HHT
       end if
    end if
  end subroutine SUBSEQUENT_HEIGHT

  subroutine ESSUBH_SITE_FAMILY(I,HHT,EMSQR,DILATE,DELAY,ELEV,IHTSER,GENTIM,TRAGE,SI,LOSTND)
    use VARCFG_MOD, only: CFG_VARIANTCD
    use DISPATCH_MOD, only: DISPATCH_UNBOUND
    implicit none

    integer :: I,IHTSER,LOSTND
    real    :: HHT,EMSQR,DILATE,DELAY,ELEV,GENTIM,TRAGE,SI

    select case (CFG_VARIANTCD)
    case ('CS')
       call HEIGHT_FROM_SITE(I,HHT,DELAY,GENTIM,TRAGE,SI,LOSTND,REFERENCE_AGE_CS,2,.true.)
    case ('LS')
       call HEIGHT_FROM_SITE(I,HHT,DELAY,GENTIM,TRAGE,SI,LOSTND,REFERENCE_AGE_LS,1,.false.)
    case ('NE')
       call HEIGHT_FROM_SITE(I,HHT,DELAY,GENTIM,TRAGE,SI,LOSTND,REFERENCE_AGE_NE,3,.false.)
    case default
       call DISPATCH_UNBOUND('ESSUBH_SITE_FAMILY')
    end select
  end subroutine ESSUBH_SITE_FAMILY

  subroutine HEIGHT_FROM_SITE(I,HHT,DELAY,GENTIM,TRAGE,SI,LOSTND,REFERENCE_AGE,FORM,INIT_HTMAX)
    use HTCALC_MOD, only: HTCALC
    use DBCHK_MOD, only: DBCHK
    use ESCOMN_MOD, only: TIME
    use CONTRL_MOD, only: ICYC
    implicit none

    integer :: I,LOSTND
    real    :: HHT,DELAY,GENTIM,TRAGE,SI
    integer, intent(in) :: REFERENCE_AGE(:),FORM
    logical, intent(in) :: INIT_HTMAX
    integer :: IAGE,IVAR,MODE0,N,ITIME
    real    :: AGE,CARAGE,YRS,H,AGET,HTG1,HTMAX
    logical :: DEBUG

    ! HTCALC returns the reference height at the first Carmean age.
    ! The site form interpolates this height before rounding DELAY.
    if (INIT_HTMAX) HTMAX = 0.0
    call DBCHK (DEBUG,'ESSUBH',6,ICYC)
    if (DEBUG) write(LOSTND,9980)ICYC
    9980 format(' ENTERING SUBROUTINE ESSUBH  CYCLE =',I5)
    IAGE = REFERENCE_AGE(I)
    CARAGE = FLOAT(IAGE)
    MODE0 = 1
    IVAR = FORM
    YRS = 0.
    H = 0.
    AGET = CARAGE
    call HTCALC (MODE0,IVAR,I,SI,YRS,H,AGET,HTMAX,&
         &HTG1,LOSTND,DEBUG)
    HHT = (H/CARAGE)*MIN(5.0,TIME-DELAY)
    if (DEBUG) write(LOSTND,*)' IN ESSUBH SI,CARAGE,TRAGE,H,HHT= ',&
         &SI,CARAGE,TRAGE,H,HHT

    if (DEBUG) write(LOSTND,*)' IN ESSUBH DELAY,TIME,GENTIM,TRAGE= ',&
         &DELAY,TIME,GENTIM,TRAGE
    N = INT(DELAY+0.5)
    if (N.lt.-3) N = -3
    DELAY = FLOAT(N)
    ITIME = INT(TIME+0.5)
    if (N.gt.ITIME) DELAY = TIME
    AGE = TIME-DELAY-GENTIM+TRAGE
    if (AGE.lt.1.0) AGE = 1.0
    TRAGE = TIME-DELAY
    if (DEBUG)write(LOSTND,*)' LEAVING ESSUBH AGE,TRAGE= ',AGE,TRAGE

    return
  end subroutine HEIGHT_FROM_SITE

end module ESSUBH_FAMILY_MOD
