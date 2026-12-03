!====================================================!
!   Estimate missing and regeneration crown ratios   !
!====================================================!
! EM $Id$
! EM implementation of DUBSCR (MOD12 + SP10), renamed DUBSCR_EM. The EM
! BINDIMPL routine binds it to the dispatcher in dispatch/dubscr_mod.f90 when
! the program is loaded; callers use the dispatcher. The bodies are unchanged.
module DUBSCR_EM_MOD
  use NATIVE_EXTENTS_MOD, only: MAXSP_TABLE => MAXSP_EM
  implicit none
  private
  public :: DUBSCR_EM

contains

  subroutine DUBSCR_EM(ISPC,D,H,CR,TPCT,TPCCF)
    use BACHLO_MOD, only: BACHLO
    use RANN_MOD, only: RANN
    use DBCHK_MOD, only: DBCHK
    implicit none

    !  THIS SUBROUTINE CALCULATES CROWN RATIOS FOR TREES INSERTED BY
    !  THE REGENERATION ESTABLISHMENT MODEL.  IT ALSO DUBS CROWN RATIOS
    !  FOR TREES IN THE INVENTORY THAT ARE MISSING CROWN RATIO
    !  MEASUREMENTS AND ARE LESS THAN 1.0 (3.0 FOR SOME SPECIES) INCHES DBH.
    !  FINALLY, IT ISUSED TO REPLACE CROWN RATIO ESTIMATES FOR ALL TREES THAT
    !  CROSS THE THRESHOLD BETWEEN THE SMALL AND LARGE TREE MODELS.

    ! Common blocks
    include 'PRGPRM.f90'
    include 'ARRAYS.f90'
    include 'PLOT.f90'
    include 'CONTRL.f90'
    include 'PDEN.f90'

    ! Variables
    logical :: DEBUG
    integer :: ISPC
    real    :: D,H,CR,TPCT,TPCCF,FCR,SD
    real    :: BCR0(MAXSP),BCR1(MAXSP),BCR2(MAXSP),BCR3(MAXSP),CRSD(MAXSP),BCR5(MAXSP),BCR6(MAXSP),&
         &BCR8(MAXSP),BCR9(MAXSP),BCR10(MAXSP)
    real    :: RDANUW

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

    !  NOTE: THE ORIGINAL SOURCE OF MOST OF THESE EQUATIONS GOES BACK
    !  TO THE 11 SPECIES VERSIONS OF THE SO AND NI VARIANTS.
    !  LL IS THE NI AF EQUATION;
    !  RM USES THE UT JU EQUATION;
    !  ALL OTHER SPECIES USE EQUATIONS FROM SO.

    !  ALSO NOTE THAT THE STANDARD DEVIATIONS HAVE BEEN MANIPULATED TO
    !  GET SOME SPECIES DIFFERENCES (FOR EXAMPLE, IN SO, WB, WL, LP, AND
    !  PP ALL USE THE SAME EQUATION BUT THE STANDARD DEVIATIONS HAVE BEEN
    !  MODIFIED TO BETTER REPRESENT THE SPECIES.)

    data BCR0(1:MAXSP_TABLE)/&
         &-1.669490, -1.669490,  -.426688,  -1.66949,   -.89014,        0.,&
         &-1.669490,  -.426688,  -.426688, -1.669490,        0.,  -.426688,&
         &0.,        0.,        0.,        0.,  -.426688,  -2.19723,&
         &0./
    data BCR1(1:MAXSP_TABLE)/&
         &-.209765,  -.209765,  -.093105,  -.209765,  -0.18026,        0.,&
         &-.209765,  -.093105,  -.093105,  -.209765,        0.,  -.093105,&
         &0.,        0.,        0.,        0.,  -.093105,        0.,&
         &0./
    data BCR2(1:MAXSP_TABLE)/&
         &0.,        0.,   .022409,        0.,    .02233,        0.,&
         &0.,   .022409,   .022409,        0.,        0.,   .022409,&
         &0.,        0.,        0.,        0.,   .022409,        0.,&
         &0./
    data BCR3(1:MAXSP_TABLE)/&
         &.003359,   .003359,   .002633,   .003359,    .00614,        0.,&
         &.003359,   .002633,   .002633,   .003359,        0.,   .002633,&
         &0.,        0.,        0.,        0.,   .002633,        0.,&
         &0./
    data BCR5(1:MAXSP_TABLE)/&
         &.011032,   .011032,        0.,   .011032,        0.,        0.,&
         &.011032,        0.,        0.,   .011032,        0.,        0.,&
         &0.,        0.,        0.,        0.,        0.,        0.,&
         &0./
    data BCR6(1:MAXSP_TABLE)/&
         &0.,        0.,  -.045532,        0.,        0.,        0.,&
         &0.,  -.045532,  -.045532,        0.,        0.,  -.045532,&
         &0.,        0.,        0.,        0.,  -.045532,        0.,&
         &0./
    data BCR8(1:MAXSP_TABLE)/&
         &.017727,   .017727,        0.,   .017727,        0.,        0.,&
         &.017727,        0.,        0.,   .017727,        0.,        0.,&
         &0.,        0.,        0.,        0.,        0.,        0.,&
         &0./
    data BCR9(1:MAXSP_TABLE)/&
         &-.000053,  -.000053,   .000022,  -.000053,        0.,        0.,&
         &-.000053,   .000022,   .000022,  -.000053,        0.,   .000022,&
         &0.,        0.,        0.,        0.,   .000022,        0.,&
         &0./
    data BCR10(1:MAXSP_TABLE)/&
         &.014098,   .014098,  -.013115,   .014098,        0.,        0.,&
         &.014098,  -.013115,  -.013115,   .014098,        0.,  -.013115,&
         &0.,        0.,        0.,        0.,  -.013115,        0.,&
         &0./
    data CRSD(1:MAXSP_TABLE)/&
         &.5000, .5000, .6957, .5000, .8871,    0., .6124, .6957, .6957,&
         &.4942,    0., .9310,    0.,    0.,    0.,    0., .9310,  .200,&
         &0./

    !  DUMMY ARGUMENT NOT USED WARNING SUPPRESSION SECTION

    RDANUW = TPCT

    !  CHECK FOR DEBUG.

    call DBCHK (DEBUG,'DUBSCR',6,ICYC)
    if (DEBUG) write(JOSTND,3)ICYC
    3 format(' ENTERING SUBROUTINE DUBSCR  CYCLE =',I5)

    !  EXPECTED CROWN RATIO IS A FUNCTION OF SPECIES, DBH, BASAL AREA, BAL,
    !  AND PCCF.  THE MODEL IS BASED ON THE LOGISTIC FUNCTION,
    !  AND RETURNS A VALUE BETWEEN ZERO AND ONE.

    CR = BCR0(ISPC) + BCR1(ISPC)*D + BCR2(ISPC)*H + BCR3(ISPC)*BA&
         &+ BCR5(ISPC)*TPCCF + BCR6(ISPC)*(AVH/H) + BCR8(ISPC)*AVH&
         &+ BCR9(ISPC)*(BA*TPCCF) + BCR10(ISPC)*RMAI

    !  A RANDOM ERROR IS ASSIGNED TO THE CROWN RATIO PREDICTION
    !  PRIOR TO THE LOGISTIC TRANSFORMATION.  LINEAR REGRESSION
    !  WAS USED TO FIT THE MODELS AND THE ELEMENTS OF CRSD
    !  ARE THE STANDARD ERRORS FOR THE LINEARIZED MODELS BY SPECIES.

    SD = CRSD(ISPC)
    10 continue
    FCR = 0.0
    if (DGSD.ge.1.0) FCR = BACHLO(0.0,SD,RANN)
    if (ABS(FCR).gt.SD) go to 10
    if (ABS(CR+FCR).ge.86.)CR = 86.
    CR = 1.0/(1.0+EXP(CR+FCR))
    if (CR .gt..95) CR = .950
    if (CR .lt..05) CR = .05
    !     IF(DEBUG)WRITE(JOSTND,600)ISPC,D,H,TBA,TPCCF,CR,FCR,RMAI,TAVH
    ! 600 FORMAT(' IN DUBSCR, ISPC=',I2,' DBH=',F4.1,' H=',F5.1,
    !    & ' TBA=',F7.3,' TPCCF=',F8.4,' CR=',F4.3,
    !    &   ' RAN ERR = ',F6.4,' RMAI= ',F9.4,' TAVH=',F9.4)
    return
  end subroutine DUBSCR_EM

end module DUBSCR_EM_MOD
