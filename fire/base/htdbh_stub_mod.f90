!==================================!
!   Provide height-diameter stub   !
!==================================!
! FIRE-BASE $Id$
!  Used by variants that have no HTDBH routine of their own; FMCROWE calls it.
! Stub of the height-diameter routine HTDBH for BC, CI, CR, EM, IE, TT and UT
! (SP08 + MOD14), renamed HTDBH_STUB. Each of these variants' BINDIMPL routine
! binds it to the dispatcher in dispatch/htdbh_mod.f90 when the program is
! loaded; callers use the dispatcher. The stub bodies are unchanged.
module HTDBH_STUB_MOD
  implicit none
  private
  public :: HTDBH_STUB

contains

  subroutine HTDBH_STUB(I10,I11,X10,X11,I12)
    implicit none

    ! Variables
    integer :: I10,I11,I12
    real    :: X10,X11

    I10 = 0
    I11 = 0
    I12 = 0

    X10 = 0.0
    X11 = 0.0

    return
  end subroutine HTDBH_STUB

end module HTDBH_STUB_MOD
