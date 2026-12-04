!=============================!
!   canada/newmist : dmmdmr   !
!=============================!
! CANADA-NEWMIST $Id$
! Checked home of DMMDMR (SP08 + MOD14). Internal callers import it from this
! module, so the compiler checks their arguments; canada/newmist/dmmdmr.f90
! keeps the legacy external procedure.
module DMMDMR_MOD
  implicit none
  private
  public :: DMMDMR

contains

  subroutine DMMDMR(New, Old)
    use CONTRL_MOD, only: ITRN
    implicit none

    ! **DMMDMR -- NISI  Date of last revision: April 9 1994

    ! Purpose:
    !   In order to keep the interim model spread equations distinct from
    ! the NISI, a different DMR array is used for the NISI. This routine
    ! copies the NISI value into the Interim model array, so that the
    ! Interim model routines can process the results in a consistent way.

    ! Called by:

    !     MISTOE

    ! Other routines called:

    !     [none]

    ! Argument list definitions:

    !     INTEGER New     (I) DMR computed by the NISI
    !     INTEGER Old     (O) DMR array used by the Interim model

    ! Local variable definitions:

    !     INTEGER i           Loop counter for the treelist records

    ! Common block variables and parameters:

    !     MAXTRE  PRGPRM

    ! Common blocks
    include 'PRGPRM.f90'

    ! Variables
    integer :: New
    integer :: Old

    dimension New(MAXTRE)
    dimension Old(MAXTRE)

    integer :: i

    do i = 1, ITRN
       Old(i) = New(i)
       100 continue
    end do

    return
  end subroutine DMMDMR

end module DMMDMR_MOD
