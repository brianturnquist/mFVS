!===================!
!   covr : cvscon   !
!===================!
! COVR $Id$
! External compatibility wrapper for CVSCON_MOD's CVSCON (SP08 + MOD14). It
! keeps the legacy external symbol and argument types for any caller not using
! the module.
subroutine CVSCON()
  use CVSCON_MOD, only: CVSCON_CHECKED => CVSCON
  implicit none
  call CVSCON_CHECKED()
  return
end subroutine CVSCON
