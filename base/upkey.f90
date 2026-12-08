!===================================!
!   Convert keywords to uppercase   !
!===================================!
! BASE $Id$
! Checked home of UPKEY (MOD10a). Internal callers import it from this module,
! so the compiler checks their arguments; base/upkey.f90 keeps the legacy
! external procedure.
module UPKEY_MOD
  implicit none
  private
  public :: UPKEY

contains

  subroutine UPKEY (KEYWRD)
    use UPCASE_MOD, only: UPCASE
    implicit none

    !  THESE ROUTINES CONVERT KEYWORDS THAT ARE INPUT IN LOWER CASE LETTERS
    !  TO UPPER CASE LETTERS.

    ! Variables
    integer :: I
    character(len=8) :: KEYWRD
    do I = 1,8
       call UPCASE(KEYWRD(I:I))
       40 continue
    end do
    return
  end subroutine UPKEY

end module UPKEY_MOD
