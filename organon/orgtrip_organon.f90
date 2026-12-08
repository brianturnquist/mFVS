!=======================!
!   organon : orgtrip   !
!=======================!
! ORGANON $Id$
! OC, OP implementation of ORGTRIP (SP08 + MOD14), renamed ORGTRIP_ORGANON.
! Each of these variants' BINDIMPL routine binds it to the dispatcher in
! dispatch/exorganon_mod.f90 when the program is loaded; callers use the
! dispatcher. The bodies are unchanged.
module ORGTRIP_ORGANON_MOD
  implicit none
  private
  public :: ORGTRIP_ORGANON

contains

  subroutine ORGTRIP_ORGANON(I,ITFN)
    use ORGANON_MOD, only: IORG
    implicit none

    !     TRIPLES TREE VARIABLES NEEDED FOR ORGANON PROCESSING.

    ! Common blocks
    include 'PRGPRM.f90'

    ! Variables
    integer :: I,ITFN

    IORG(ITFN) = IORG(I)

    return
  end subroutine ORGTRIP_ORGANON

end module ORGTRIP_ORGANON_MOD
