!================!
!   rd : rdinf   !
!================!
! RD $Id$
! External compatibility wrapper for RDINF_MOD's RDINF (SP08 + MOD14). It keeps
! the legacy external symbol and argument types for any caller not using the
! module.
subroutine RDINF()
  use RDINF_MOD, only: RDINF_CHECKED => RDINF
  implicit none
  call RDINF_CHECKED()
  return
end subroutine RDINF
