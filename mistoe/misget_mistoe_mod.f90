!=====================!
!   mistoe : misget   !
!=====================!
! MISTOE $Id$
! AK, BC, BM, CA, CI, CR, EC, EM, IE, KT, NC, OC, OP, PN, SO, TT, UT, WC, WS
! implementation of MISGET (SP08 + MOD14), renamed MISGET_MISTOE. Each of these
! variants' BINDIMPL routine binds it to the dispatcher in
! dispatch/exmist_mod.f90 when the program is loaded; callers use the
! dispatcher. The bodies are unchanged.
module MISGET_MISTOE_MOD
  implicit none
  private
  public :: MISGET_MISTOE

contains

  subroutine MISGET_MISTOE(ITREE,IDMR)

    !  Purpose:
    !     Gets dwarf mistletoe rating (stored in array IMIST) for the
    !  current tree record.

    !  Call list definitions:
    !     ITREE:  (I) Current tree record number.
    !     IDMR:   (O) Dwarf mistletoe rating for current tree record.

    !  Common block variables and parameters:
    !     IMIST:  From MISCOM; array containing tree record DMR's.

    use MISCOM_MOD, only: IMIST
    implicit none

    !.... Parameter include files.

    ! Common blocks
    include 'PRGPRM.f90'

    !.... Common include files.


    ! Variables
    integer :: IDMR,ITREE

    !.... Get dwarf mistletoe rating for current tree.

    IDMR = IMIST(ITREE)

    return
  end subroutine MISGET_MISTOE

end module MISGET_MISTOE_MOD
