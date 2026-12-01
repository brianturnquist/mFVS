!=================!
!   rd : rdoagm   !
!=================!
! RD $Id$
! External compatibility wrapper for RDOAGM_MOD's RDOAGM (SP08 + MOD14). It
! keeps the legacy external symbol and argument types for any caller not using
! the module.
subroutine RDOAGM()
  use RDOAGM_MOD, only: RDOAGM_CHECKED => RDOAGM
  implicit none
  call RDOAGM_CHECKED()
  return
end subroutine RDOAGM
