!=================!
!   rd : rdcloc   !
!=================!
! RD $Id$
! External compatibility wrapper for RDCLOC_MOD's RDCLOC (SP08 + MOD14). It
! keeps the legacy external symbol and argument types for any caller not using
! the module.
subroutine RDCLOC()
  use RDCLOC_MOD, only: RDCLOC_CHECKED => RDCLOC
  implicit none
  call RDCLOC_CHECKED()
  return
end subroutine RDCLOC
