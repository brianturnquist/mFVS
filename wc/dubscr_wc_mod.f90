!====================================================!
!   Estimate missing and regeneration crown ratios   !
!====================================================!
! WC $Id$
! OP, PN, WC implementation of DUBSCR (MOD12 + SP10), renamed DUBSCR_WC. Each
! of these variants' BINDIMPL routine binds it to the dispatcher in
! dispatch/dubscr_mod.f90 when the program is loaded; callers use the
! dispatcher. The bodies are unchanged.
module DUBSCR_WC_MOD
  implicit none
  private
  public :: DUBSCR_WC

contains

  subroutine DUBSCR_WC(ISPC,D,H,PRD,QMDPLT,CR,TPCT,TPCCF)
    use BACHLO_MOD, only: BACHLO
    use RANN_MOD, only: RANN
    use DBCHK_MOD, only: DBCHK
    implicit none

    !  THIS SUBROUTINE CALCULATES CROWN RATIOS FOR TREES
    !  IN THE INVENTORY THAT ARE MISSING CROWN RATIO
    !  MEASUREMENTS AND ARE LESS THAN 1.0 INCH DBH.

    !  ALSO USED TO DUB CROWN RATIOS FOR ALL DEAD TREES.

    !  SF,WF,GF,AF,RF,NF,ES  USES BCR_(1) COEFFICIENTS
    !  DF USES BCR_(2) COEFFICIENTS
    !  YC,IC,RC,WH,MH USES BCR_(3) COEFFICIENTS
    !  LP,JP,SP,WP,PP,LL,WB,KP,PY USES BCR_(4) COEFFICIENTS
    !  BM,RA,WA,PB,GC,AS,CO,WO,DG,HW,BC,WI CONSTANT ICR=5
    !  J  CONSTANT ICR=9

    ! Common blocks
    include 'PRGPRM.f90'
    include 'ARRAYS.f90'
    include 'PLOT.f90'
    include 'CONTRL.f90'
    include 'PDEN.f90'

    ! Variables
    logical :: DEBUG
    real    :: BCR0(6),BCR1(6),BCR2(6),CRSD(6)
    real    :: CR,D,FCR,H,HDR,PRD,QMDPLT,SD,TPCCF,TPCT
    integer :: IMAP(39),ISPC,IISPC
    real    :: RDANUW

    data IMAP/7*1,2*3,1,5*4,2*2,3*3,8*5,6,4*4,6*5/

    data BCR0/&
         &8.042774, 8.477025, 7.558538, 6.489813, 5.000000, 9.000000/
    data BCR1/&
         &0.007198, -0.018033, -0.015637, -0.029815, 0.000000, 0.000000/
    data BCR2/&
         &-0.016163, -0.018140, -0.009064, -0.009276, 0.000000, 0.000000/
    data CRSD/&
         &1.3167, 1.3756, 1.9658, 2.0426, 0.5, 0.5/

    !  DUMMY ARGUMENT NOT USED WARNING SUPPRESSION SECTION

    RDANUW = D
    RDANUW = TPCCF
    RDANUW = TPCT

    !  CHECK FOR DEBUG.

    call DBCHK (DEBUG,'DUBSCR',6,ICYC)

    !  EXPECTED CROWN RATIO IS A FUNCTION OF SPECIES, HEIGHT,
    !  AND BASAL AREA. THE EQUATION RETURNS A CROWN CODE VALUE 0-9

    IISPC = IMAP(ISPC)

    ! EXPECTED CROWN RATIO FOR RW IS A FUNCTION OF DBH, HEIGHT DIAMETER
    ! RATIO (H/D), RELATIVE DENSITY AND RELATIVE DIAMETER THE MODEL IS BASED
    ! ON THE LOGISTIC FUNCTION, AND RETURNS A VALUE BETWEEN ZERO AND ONE.

    ! CALCULATE HDR
    HDR = (H*12)/D

    ! RW CR CALCULATION
    if (ISPC .eq.17) then
       CR = -1.021064 + 0.309296*LOG(HDR) +&
            &0.869720*PRD - 0.116274*(D/QMDPLT)

       ! RW DEBUG
       if (DEBUG)write(JOSTND,*)'IN DUBSCR - RW',' D=',D,' H=',H,&
            &' PRD=',PRD,' QMDPLT=',QMDPLT,' HDR=', HDR,' CR=',CR

       !  EXPECTED CROWN RATIO IS A FUNCTION OF SPECIES, HEIGHT,
       !  AND BASAL AREA. THE EQUATION RETURNS A CROWN CODE VALUE 0-9

       ! ALL OTHER SPECIES CR CALCULATION
    else
       CR = BCR0(IISPC) + BCR1(IISPC)*H + BCR2(IISPC)*BA
    end if

    !  ASSIGN A RANDOM ERROR TO THE CROWN RATIO PREDICTION
    !  VALUES OF CRSD ARE THE STANDARD ERROR VALUES FROM REGRESSION
    !  REDWOOD GETS VALUE OF 0.15 ASSIGNED TO REFLECT NEW CR
    !  EQUATION.Coo

    SD = CRSD(IISPC)
    if (ISPC .eq.17) SD = 0.15
    10 FCR = BACHLO(0.0,SD,RANN)
    if (ABS(FCR).gt.SD) go to 10
    if (DEBUG)write(JOSTND,*)' IN DUBSCR H,BA,CR,FCR= ',&
         &H,BA,CR,FCR
    CR = CR+FCR

    !  CONVERT CODE VALUE TO A CROWN RATIO PROPORTION 0-1.

    if (ISPC .eq.17) then
       CR = 1.0/(1.0 + EXP(CR))
    else
       CR = ((CR-1.0)*10.0 + 1.0) / 100.
    end if

    if (CR .gt..95) CR = .95
    if (CR .lt..05) CR = .05

    if (DEBUG)write(JOSTND,600)ISPC,H,BA,CR
    600 format(' IN DUBSCR, ISPC= ',I2,' H= ',F5.1,' BA= ',F9.4,&
         &' CR= ',F4.3)
    return
  end subroutine DUBSCR_WC

end module DUBSCR_WC_MOD
