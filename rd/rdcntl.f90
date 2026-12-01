!=================!
!   rd : rdcntl   !
!=================!
! RD $Id$
! External compatibility wrapper for RDCNTL_MOD's RDCNTL (SP08 + MOD14). It
! keeps the legacy external symbol and argument types for any caller not using
! the module.
subroutine RDCNTL()
  use RDCNTL_MOD, only: RDCNTL_CHECKED => RDCNTL
  implicit none
  call RDCNTL_CHECKED()
  return
end subroutine RDCNTL
