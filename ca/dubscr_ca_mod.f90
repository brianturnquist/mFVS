!====================================================!
!   Estimate missing and regeneration crown ratios   !
!====================================================!
! CA $Id$
! CA, OC implementation of DUBSCR (MOD12 + SP10), renamed DUBSCR_CA. Each of
! these variants' BINDIMPL routine binds it to the dispatcher in
! dispatch/dubscr_mod.f90 when the program is loaded; callers use the
! dispatcher. The bodies are unchanged.
module DUBSCR_CA_MOD
  use NATIVE_EXTENTS_MOD, only: MAXSP_TABLE => MAXSP_CA
  implicit none
  private
  public :: DUBSCR_CA

contains

  subroutine DUBSCR_CA(ISPC,D,H,PRD,QMDPLT,CR,TPCT,TPCCF)
    use BACHLO_MOD, only: BACHLO
    use RANN_MOD, only: RANN
    use DBCHK_MOD, only: DBCHK
    implicit none

    !  THIS SUBROUTINE CALCULATES CROWN RATIOS FOR TREES
    !  IN THE INVENTORY THAT ARE MISSING CROWN RATIO
    !  MEASUREMENTS AND ARE LESS THAN 1.0 INCH DBH.

    !  FIRS AND SPRUCES USE BCR_(1) COEFFICIENTS
    !  DOUGLAS-FIR USES BCR_(2) COEFFICIENTS
    !  CEDARS AND HEMLOCKS USE BCR_(3) COEFFICIENTS
    !  PINES AND PACIFIC YEW USE BCR_(4) COEFFICIENTS
    !  HARDWOODS USE BCR_(5) COEFFICIENTS (CONSTANT ICR=5)
    !  JUNIPER USE BCR_(6) COEFFICIENTS (CONSTANT ICR=9)

    ! Common blocks
    include 'PRGPRM.f90'
    include 'ARRAYS.f90'
    include 'PLOT.f90'
    include 'CONTRL.f90'
    include 'PDEN.f90'

    ! Variables
    logical :: DEBUG
    real    :: BCR0(7),BCR1(7),BCR2(7),CRSD(7)
    integer :: IMAP(MAXSP),ISPC,IISPC
    real    :: TPCCF,TPCT,CR,H,D,SD,FCR,PRD,QMDPLT
    real    :: HDR
    real    :: RDANUW

    data IMAP(1:MAXSP_TABLE)/3*3, 3*1, 2, 2*3, 11*4, 6, 1, 7, 2*4, 24*5, 7/

    data BCR0/&
         &8.042774, 8.477025, 7.558538, 6.489813, 5.000000, 9.000000,&
         &0.000000/
    data BCR1/&
         &0.007198, -0.018033, -0.015637, -0.029815, 0.000000, 0.000000,&
         &0.000000/
    data BCR2/&
         &-0.016163, -0.018140, -0.009064, -0.009276, 0.000000, 0.000000,&
         &0.000000/
    data CRSD/&
         &1.3167, 1.3756, 1.9658, 2.0426, 0.5, 0.5, 0.15/

    !  CHECK FOR DEBUG.

    call DBCHK (DEBUG,'DUBSCR',6,ICYC)

    !  DUMMY ARGUMENT NOT USED WARNING SUPPRESSION SECTION

    RDANUW = D
    RDANUW = TPCCF
    RDANUW = TPCT

    !  MAP SPECIES

    IISPC = IMAP(ISPC)

    ! EXPECTED CROWN RATIO FOR RW/GS IS A FUNCTION OF DBH, HEIGHT DIAMETER
    ! RATIO (H/D), RELATIVE DENSITY AND RELATIVE DIAMETER THE MODEL IS BASED
    ! ON THE LOGISTIC FUNCTION, AND RETURNS A VALUE BETWEEN ZERO AND ONE.

    ! CALCULATE HDR
    HDR = (H*12)/D

    ! RW AND GS CR CALCULATION
    if (ISPC .eq.23.or. ISPC .eq.50) then
       CR = -1.021064 + 0.309296*LOG(HDR) +&
            &0.869720*PRD - 0.116274*(D/QMDPLT)

       ! RW/GS DEBUG
       if (DEBUG)write(JOSTND,*)'IN DUBSCR - RW/GS',' D=',D,' H=',H,&
            &' PRD=',PRD,' QMDPLT=',QMDPLT,' HDR=', HDR,' CR=',CR

       !  EXPECTED CROWN RATIO IS A FUNCTION OF SPECIES, HEIGHT,
       !  AND BASAL AREA. THE EQUATION RETURNS A CROWN CODE VALUE 0-9

       ! ALL OTHER SPECIES CR CALCULATION
    else
       CR = BCR0(IISPC) + BCR1(IISPC)*H + BCR2(IISPC)*BA
    end if

    !  ASSIGN A RANDOM ERROR TO THE CROWN RATIO PREDICTION
    !  VALUES OF CRSD ARE THE STANDARD ERROR VALUES FROM REGRESSION

    SD = CRSD(IISPC)
    10 FCR = BACHLO(0.0,SD,RANN)
    if (ABS(FCR).gt.SD) go to 10
    CR = CR+FCR

    !  CONVERT CODE VALUE TO A CROWN RATIO PROPORTION (0-1)

    if (ISPC .eq.23.or. ISPC .eq.50) then
       CR = 1/(1 + EXP(CR))
    else
       CR = ((CR-1.0)*10.0 + 1.0)/100.
    end if
    if (CR .gt..95) CR = .95
    if (CR .lt..05) CR = .05
    if (DEBUG)write(JOSTND,600)ISPC,H,BA,CR,FCR
    600 format(' IN DUBSCR, ISPC= ',I2,' H= ',F5.1,' BA= ',F9.4,&
         &' CR= ',F4.3,' RAN ERR= ',F6.4)
    return
  end subroutine DUBSCR_CA

end module DUBSCR_CA_MOD
