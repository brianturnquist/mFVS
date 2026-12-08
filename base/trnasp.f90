!=================================!
!   Convert azimuths to radians   !
!=================================!
! BASE $Id$
! Checked home of TRNASP (MOD13c). Internal callers import it from this module,
! so the compiler checks its arguments; base/trnasp.f90 keeps the legacy
! external procedure.
module TRNASP_MOD
  implicit none
  private
  public :: TRNASP

contains

  subroutine TRNASP
    use PLOT_MOD, only: ASPECT
    implicit none

    !  TRNASP DECODES THE INPUT AZIMUTH VALUE GIVEN IN DEGREES AND CONVERTS
    !  THE VALUE TO RADIANS. THE VALUE IS THEN ASSIGNED TO THE VARIABLE
    !  ASPECT.

    ! Common blocks
    include 'PRGPRM.f90'

    !   CONVERT ASPECT TO RADIANS.

    ASPECT = ASPECT*0.0174533
    return
  end subroutine TRNASP

end module TRNASP_MOD
