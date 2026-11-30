!============================================!
!   Sort indexed values in ascending order   !
!============================================!
! BASE $Id$
! External compatibility wrapper for IQRSRT_MOD's IQRSRT (MOD10b). It keeps
! the legacy external symbol and argument types for API clients and any caller
! not yet using the module.
subroutine IQRSRT(LIST,N)
  use IQRSRT_MOD, only: IQRSRT_CHECKED => IQRSRT
  implicit none
  integer :: LIST(N),N
  call IQRSRT_CHECKED(LIST,N)
  return
end subroutine IQRSRT
