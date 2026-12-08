!==================================!
!   Convert strings to uppercase   !
!==================================!
! BASE $Id$
! Checked home of UPCASE (MOD10a). Internal callers import it from this
! module, so the compiler checks their arguments; base/upcase.f90 keeps the
! legacy external procedure.
module UPCASE_MOD
  implicit none
  private
  public :: UPCASE

contains

  subroutine UPCASE (C)
    implicit none

    ! Variables
    integer :: IP
    character(len=1) :: C
    character(len=26) :: UPPER
    character(len=26) :: LOWER
    data UPPER /'ABCDEFGHIJKLMNOPQRSTUVWXYZ'/
    data LOWER /'abcdefghijklmnopqrstuvwxyz'/
    IP = INDEX(LOWER,C)
    if (IP.gt.0) C = UPPER(IP:IP)
    return
  end subroutine UPCASE

end module UPCASE_MOD
