!=================!
!   rd : rdmort   !
!=================!
! RD $Id$
! External compatibility wrapper for RDMORT_MOD's RDMORT (SP08 + MOD14). It
! keeps the legacy external symbol and argument types for any caller not using
! the module.
subroutine RDMORT()
  use RDMORT_MOD, only: RDMORT_CHECKED => RDMORT
  implicit none
  call RDMORT_CHECKED()
  return
end subroutine RDMORT
