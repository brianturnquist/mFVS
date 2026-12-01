!=================!
!   rd : rdpush   !
!=================!
! RD $Id$
! External compatibility wrapper for RDPUSH_MOD's RDPUSH (SP08 + MOD14). It
! keeps the legacy external symbol and argument types for any caller not using
! the module.
subroutine RDPUSH()
  use RDPUSH_MOD, only: RDPUSH_CHECKED => RDPUSH
  implicit none
  call RDPUSH_CHECKED()
  return
end subroutine RDPUSH
