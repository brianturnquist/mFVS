!=============================================!
!   Carry diameter growth prediction errors   !
!=============================================!
! BASE $Id$
! Checked home of DGSCOR (MOD13e). Internal callers import it from this module,
! so the compiler checks its arguments; base/dgscor.f90 keeps the legacy
! external procedure.
module DGSCOR_MOD
  implicit none
  private
  public :: DGSCOR

contains

  subroutine DGSCOR (SSIG,FRM,RHO,RHOCP,IT)
    use BACHLO_MOD, only: BACHLO
    use RANN_MOD, only: RANN
    use ARRAYS_MOD, only: OLDRN, WK2
    implicit none

    !  THIS SUBROUTINE CALCULATES THE ERROR IN DIAMETER GROWTH PREDICTION
    !  THAT WILL BE CARRIED OVER INTO THE NEXT CYCLE.

    ! Common blocks
    include 'PRGPRM.f90'
    include 'CONTRL.f90'
    include 'PLOT.f90'


    ! Variables
    integer :: IT
    real    :: RHOCP,RHO,FRM,SSIG,DDS

    !   IF NOT TRIPLING, ASSIGN DIAMETER GROWTH FROM A NORMAL
    !   DISTRIBUTION ABOUT PREDICTED LN(DDS). DISTRIBUTION IS BOUNDED
    !   TO + OR - DGSD STANDARD DEVIATIONS.

    FRM = 0.0
    if (DGSD .lt. 1.0) go to 25
    20 continue
    FRM = BACHLO(0.0,SSIG,RANN)
    FRM = FRM*RHOCP+RHO*OLDRN(IT)
    if (ABS(FRM).gt.DGSD*SSIG) go to 20
    25 continue
    DDS = WK2(IT)
    if (DDS.gt.5.0) then
       FRM = 0.0
    else
       if (DDS.gt.4.) FRM = (DDS-4.)*FRM
    end if
    OLDRN(IT) = FRM
    FRM = EXP(FRM)
    return
  end subroutine DGSCOR

end module DGSCOR_MOD
