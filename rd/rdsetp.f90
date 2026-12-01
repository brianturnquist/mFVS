!=================!
!   rd : rdsetp   !
!=================!
! RD $Id$
! External compatibility wrapper for RDSETP_MOD's RDSETP (SP08 + MOD14). It
! keeps the legacy external symbol and argument types for any caller not using
! the module.
subroutine RDSETP()
  use RDSETP_MOD, only: RDSETP_CHECKED => RDSETP
  implicit none
  call RDSETP_CHECKED()
  return
end subroutine RDSETP
