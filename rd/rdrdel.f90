!=================!
!   rd : rdrdel   !
!=================!
! RD $Id$
! External compatibility wrapper for RDRDEL_MOD's RDRDEL (SP08 + MOD14). It
! keeps the legacy external symbol and argument types for any caller not using
! the module.
subroutine RDRDEL()
  use RDRDEL_MOD, only: RDRDEL_CHECKED => RDRDEL
  implicit none
  call RDRDEL_CHECKED()
  return
end subroutine RDRDEL
