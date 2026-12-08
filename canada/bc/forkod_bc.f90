!============================!
!   Translate forest codes   !
!============================!
! CANADA-BC $Id$
! BC implementation of FORKOD (MOD12 + SP10), renamed FORKOD_BC. The BC
! BINDIMPL routine binds it to the dispatcher in dispatch/forkod_mod.f90 when
! the program is loaded; callers use the dispatcher. The bodies are unchanged.
module FORKOD_BC_MOD
  implicit none
  private
  public :: FORKOD_BC

contains

  subroutine FORKOD_BC
    use PLOT_MOD, only: KODFOR
    implicit none

    !     DUMMY ENTRY POINT; KODFOR NOT USED BY BC VARIANT

    ! Common blocks
    include 'PRGPRM.f90'

    KODFOR = 0

    return
  end subroutine FORKOD_BC

end module FORKOD_BC_MOD
