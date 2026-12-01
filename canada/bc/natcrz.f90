!========================!
!   canada/bc : natcrz   !
!========================!
! CANADA-BC $Id$
! External compatibility wrapper for NATCRZ_MOD's NATCRZ (MOD12f). It keeps
! the legacy external symbol and argument types for any caller not using the
! module.
subroutine NATCRZ(IWHO)
  use NATCRZ_MOD, only: NATCRZ_CHECKED => NATCRZ
  implicit none
  integer :: IWHO
  call NATCRZ_CHECKED(IWHO)
  return
end subroutine NATCRZ
