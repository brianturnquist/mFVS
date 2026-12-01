!========================!
!   canada/on : rgnthw   !
!========================!
! CANADA-ON $Id$
! Checked home of RGNTHW (MOD12f). Internal callers import it from this
! module, so the compiler checks their arguments; canada/on/rgnthw.f90 keeps
! the legacy external procedure.
module RGNTHW_MOD
  implicit none
  private
  public :: RGNTHW

contains

  subroutine RGNTHW(LESTB,ITRNIN)
    implicit none

    !  ROUTINE NOT USED IN ON VARIANT; PRESERVED FOR COMPATIBILTIY WITH OLD CALLS

    ! Variables
    logical :: LESTB
    integer :: ITRNIN

    return
  end subroutine RGNTHW

end module RGNTHW_MOD
