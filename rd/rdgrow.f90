!=================!
!   rd : rdgrow   !
!=================!
! RD $Id$
! External compatibility wrapper for RDGROW_MOD's RDGROW (SP08 + MOD14). It
! keeps the legacy external symbol and argument types for any caller not using
! the module.
subroutine RDGROW()
  use RDGROW_MOD, only: RDGROW_CHECKED => RDGROW
  implicit none
  call RDGROW_CHECKED()
  return
end subroutine RDGROW
