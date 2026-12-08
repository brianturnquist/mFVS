!======================!
!   mistoe : misputz   !
!======================!
! MISTOE $Id$
! AK, BM, CA, CI, CR, EC, EM, IE, KT, NC, OC, OP, PN, SO, TT, UT, WC, WS
! implementation of MISPUTZ, MISPUT (SP08 + MOD14), renamed MISPUTZ_MISTOE,
! MISPUT_MISTOE. Each of these variants' BINDIMPL routine binds them to the
! dispatcher in dispatch/exmist_mod.f90 when the program is loaded; callers use
! the dispatcher. The bodies are unchanged.
module MISPUTZ_MISTOE_MOD
  implicit none
  private
  public :: MISPUTZ_MISTOE, MISPUT_MISTOE

contains

  subroutine MISPUTZ_MISTOE(ITREE,IDMR)

    !  Purpose:
    !     Sets dwarf mistletoe rating (stored in array IMIST) for the
    !  current tree record to the value passed in IDMR, and zeros
    !  elements in 3 DM arrays.
    !     Entry point MISPUT omits zeroing DM arrays, and is the same
    !  as the previous (before Sept. 1993) MISPUT code.

    !  Call list definitions:
    !     ITREE:  (I) Current tree record number.
    !     IDMR:   (I) Mistletoe rating to put into IMIST for current tree.

    !  Common block variables and parameters:
    !     IMIST:  From MISCOM; array containing tree record DMR's.

    use MISCOM_MOD, only: IMIST
    implicit none

    !.... Parameter include files.

    ! Common blocks
    include 'PRGPRM.f90'

    !.... Common include files.


    !.... Variable declarations.

    ! Variables
    integer :: IDMR,ITREE

    !.... Set zeros for initial values of DM variables.
    !.... At this time, MISPUTZ and MISPUT are equivalent.

    entry MISPUT_MISTOE(ITREE,IDMR)

    !.... Check for valid dwarf mistletoe rating.

    if (IDMR.ge.0.and.IDMR.le.6) then

       !....    Put value into IMIST for current tree record number.

       IMIST(ITREE) = IDMR

    else

       !....    Print error message and return.

       print*,' *MISPUT* Invalid dwarf mistletoe rating (',&
            &IDMR, ') input for tree ', ITREE
    end if

    return
  end subroutine MISPUTZ_MISTOE

end module MISPUTZ_MISTOE_MOD
