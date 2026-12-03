!====================================================!
!   Estimate missing and regeneration crown ratios   !
!====================================================!
! SO $Id$
! SO implementation of DUBSCR (MOD12 + SP10), renamed DUBSCR_SO. The SO
! BINDIMPL routine binds it to the dispatcher in dispatch/dubscr_mod.f90 when
! the program is loaded; callers use the dispatcher. The bodies are unchanged.
module DUBSCR_SO_MOD
  use NATIVE_EXTENTS_MOD, only: MAXSP_TABLE => MAXSP_SO
  implicit none
  private
  public :: DUBSCR_SO

contains

  subroutine DUBSCR_SO(ISPC,D,H,CR,TPCT,TPCCF)
    use BACHLO_MOD, only: BACHLO
    use RANN_MOD, only: RANN
    use DBCHK_MOD, only: DBCHK
    implicit none

    !  THIS SUBROUTINE CALCULATES CROWN RATIOS FOR TREES INSERTED BY
    !  THE REGENERATION ESTABLISHMENT MODEL.  IT ALSO DUBS CROWN RATIOS
    !  FOR TREES IN THE INVENTORY THAT ARE MISSING CROWN RATIO
    !  MEASUREMENTS AND ARE LESS THAN 5.0 INCHES DBH.  FINALLY, IT IS
    !  USED TO REPLACE CROWN RATIO ESTIMATES FOR ALL TREES THAT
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

    !  DUMMY ARGUMENT NOT USED WARNING SUPPRESSION SECTION

    RDANUW = TPCT

    ! Check whether debugging is enabled
    call DBCHK (DEBUG,'DUBSCR',6,ICYC)
    if (DEBUG) write(JOSTND,3)ICYC
    3 format(' ENTERING SUBROUTINE DUBSCR  CYCLE =',I5)

    !  SPECIES ORDER:
    !  1=WP,  2=SP,  3=DF,  4=WF,  5=MH,  6=IC,  7=LP,  8=ES,  9=SH,  10=PP,
    ! 11=JU, 12=GF, 13=AF, 14=SF, 15=NF, 16=WB, 17=WL, 18=RC, 19=WH,  20=PY,
    ! 21=WA, 22=RA, 23=BM, 24=AS, 25=CW, 26=CH, 27=WO, 28=WI, 29=GC,  30=MC,
    ! 31=MB, 32=OS, 33=OH

    data BCR2(1:MAXSP_TABLE)/&
         &.000000,   .000000,   .022409,   .022409,   .022409,&
         &.022409,   .000000,   .022409,  0.007198,   .000000,&
         &.000000,   .022409,   .022409,   .022409,  0.007198,&
         &.000000,   .000000,   .022409, -0.015637, -0.029815,&
         &.000000,   .000000,   .000000,   .022409,   .000000,&
         &.000000, -0.029815,   .000000,   .000000,   .000000,&
         &.000000,   .022409,   .000000/

    data BCR1(1:MAXSP_TABLE)/&
         &-.209765,  -.209765,  -.093105,  -.093105,  -.093105,&
         &-.093105,  -.209765,  -.093105,       0.0,  -.209765,&
         &.000000,  -.093105,  -.093105,  -.093105,   .000000,&
         &-.209765,  -.209765,  -.093105,   .000000,   .000000,&
         &.000000,   .000000,   .000000,  -.093105,   .000000,&
         &.000000,   .000000,   .000000,   .000000,   .000000,&
         &.000000,  -.093105,   .000000/

    data BCR5(1:MAXSP_TABLE)/&
         &.011032,   .011032,   .000000,   .000000,   .000000,&
         &.000000,   .011032,   .000000,   .000000,   .011032,&
         &.000000,   .000000,   .000000,   .000000,   .000000,&
         &.011032,   .011032,   .000000,   .000000,   .000000,&
         &.000000,   .000000,   .000000,   .000000,   .000000,&
         &.000000,   .000000,   .000000,   .000000,   .000000,&
         &.000000,   .000000,   .000000/

    data BCR6(1:MAXSP_TABLE)/&
         &.000000,   .000000,  -.045532,  -.045532,  -.045532,&
         &-.045532,   .000000,  -.045532,       0.0,   .000000,&
         &.000000,  -.045532,  -.045532,  -.045532,   .000000,&
         &.000000,   .000000,  -.045532,   .000000,   .000000,&
         &.000000,   .000000,   .000000,  -.045532,   .000000,&
         &.000000,   .000000,   .000000,   .000000,   .000000,&
         &.000000,  -.045532,   .000000/

    data BCR8(1:MAXSP_TABLE)/&
         &.017727,   .017727,   .000000,   .000000,   .000000,&
         &.000000,   .017727,   .000000,   .000000,   .017727,&
         &.000000,   .000000,   .000000,   .000000,   .000000,&
         &.017727,   .017727,   .000000,   .000000,   .000000,&
         &.000000,   .000000,   .000000,   .000000,   .000000,&
         &.000000,   .000000,   .000000,   .000000,   .000000,&
         &.000000,   .000000,   .000000/

    data BCR3(1:MAXSP_TABLE)/&
         &.003359,   .003359,   .002633,   .002633,   .002633,&
         &.002633,   .003359,   .002633, -0.016163,   .003359,&
         &.000000,   .002633,   .002633,   .002633, -0.016163,&
         &.003359,   .003359,   .002633, -0.009064, -0.009276,&
         &.000000,   .000000,   .000000,   .002633,   .000000,&
         &.000000, -0.009276,   .000000,   .000000,   .000000,&
         &.000000,   .002633,   .000000/

    data BCR9(1:MAXSP_TABLE)/&
         &-.000053,  -.000053,   .000022,   .000022,   .000022,&
         &.000022,  -.000053,   .000022,       0.0,  -.000053,&
         &.000000,   .000022,   .000022,   .000022,   .000000,&
         &-.000053,  -.000053,   .000022,   .000000,   .000000,&
         &.000000,   .000000,   .000000,   .000022,   .000000,&
         &.000000,   .000000,   .000000,   .000000,   .000000,&
         &.000000,   .000022,   .000000/

    data BCR10(1:MAXSP_TABLE)/&
         &.014098,   .014098,  -.013115,  -.013115,  -.013115,&
         &-.013115,   .014098,  -.013115,       0.0,   .014098,&
         &.000000,  -.013115,  -.013115,  -.013115,   .000000,&
         &.014098,   .014098,  -.013115,   .000000,   .000000,&
         &.000000,   .000000,   .000000,  -.013115,   .000000,&
         &.000000,   .000000,   .000000,   .000000,   .000000,&
         &.000000,  -.013115,   .000000/

    data BCR0(1:MAXSP_TABLE)/&
         &-1.66949, -1.669490,  -.426688,  -.426688,  -.426688,&
         &-.426688, -1.669490,  -.426688,  8.042774, -1.669490,&
         &-2.19723,  -.426688,  -.426688,  -.426688,  8.042774,&
         &-1.66949, -1.669490,  -.426688,  7.558538,  6.489813,&
         &5.0,       5.0,       5.0,  -.426688,       5.0,&
         &5.0,  6.489813,       5.0,       5.0,       5.0,&
         &5.0,  -.426688,       5.0/

    data CRSD(1:MAXSP_TABLE)/&
         &.5000, .5000, .6957, .6957, .6957,&
         &.9310, .6124, .6957,1.3167, .4942,&
         &0.200, .6957, .6957, .6957,1.3167,&
         &.5000, .5000, .6957,1.9658,2.0426,&
         &0.500, 0.500, 0.500, .9310, 0.500,&
         &0.500,2.0426, 0.500, 0.500, 0.500,&
         &0.500, .6957, 0.500/

    !  CHECK FOR DEBUG.

    !     CALL DBCHK (DEBUG,'DUBSCR',6,ICYC)

    !  EXPECTED CROWN RATIO IS A FUNCTION OF SPECIES, DBH, BASAL AREA, BAL,
    !  AND PCCF.  THE MODEL IS BASED ON THE LOGISTIC FUNCTION,
    !  AND RETURNS A VALUE BETWEEN ZERO AND ONE.

    CR = BCR2(ISPC)*H&
         &+ BCR1(ISPC)*D&
         &+ BCR5(ISPC)*TPCCF&
         &+ BCR6(ISPC)*(AVH/H)&
         &+ BCR8(ISPC)*AVH&
         &+ BCR3(ISPC)*BA&
         &+ BCR9(ISPC)*(BA*TPCCF)&
         &+ BCR10(ISPC)*RMAI&
         &+ BCR0(ISPC)

    !  A RANDOM ERROR IS ASSIGNED TO THE CROWN RATIO PREDICTION
    !  PRIOR TO THE LOGISTIC TRANSFORMATION.  LINEAR REGRESSION
    !  WAS USED TO FIT THE MODELS AND THE ELEMENTS OF CRSD
    !  ARE THE STANDARD ERRORS FOR THE LINEARIZED MODELS BY SPECIES.

    SD = CRSD(ISPC)
    10 FCR = BACHLO(0.0,SD,RANN)
    if (ABS(FCR).gt.SD) go to 10

    select case (ISPC)
    case(1:8,10:14,16:18,24,32)
       if (ABS(CR+FCR).ge.86.)CR = 86.
       CR = 1.0/(1.0+EXP(CR+FCR))
    case default
       CR = ((CR-1.0)*10.0 + 1.0)/100.
    end select

    if (CR .gt..95) CR = .950
    if (CR .lt..05) CR = .05
    if (DEBUG)write(JOSTND,600)ISPC,D,H,BA,TPCCF,CR,FCR,RMAI,AVH
    600 format(' IN DUBSCR, ISPC=',I2,' DBH=',F4.1,' H=',F5.1,&
         &' TBA=',F7.3,' TPCCF=',F8.4,' CR=',F4.3,&
         &' RAN ERR = ',F6.4,' RMAI= ',F9.4,' TAVH=',F9.4)
    return
  end subroutine DUBSCR_SO

end module DUBSCR_SO_MOD
