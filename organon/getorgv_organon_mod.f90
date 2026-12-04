!=======================!
!   organon : getorgv   !
!=======================!
! ORGANON $Id$
! OC, OP implementation of GETORGV (SP08 + MOD14), renamed GETORGV_ORGANON.
! Each of these variants' BINDIMPL routine binds it to the dispatcher in
! dispatch/exorganon_mod.f90 when the program is loaded; callers use the
! dispatcher. The bodies are unchanged.
module GETORGV_ORGANON_MOD
  implicit none
  private
  public :: GETORGV_ORGANON

contains

  subroutine GETORGV_ORGANON(I,VALU)
    use ORGANON_MOD, only: OAHT, OCC
    implicit none

    !  SUBROUTINE TO RETURN EVENT MONITOR VARIABLES

    ! Common blocks
    include 'PRGPRM.f90'

    ! Variables
    integer :: I
    real    :: VALU

    select case (I)
    case(1)
       VALU = OCC
    case(2)
       VALU = OAHT
    end select

    return
  end subroutine GETORGV_ORGANON

end module GETORGV_ORGANON_MOD
