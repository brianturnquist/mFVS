!=================!
!   rd : rdbbdo   !
!=================!
! RD $Id$
! External compatibility wrapper for RDBBDO_MOD's RDBBDO (SP08 + MOD14). It
! keeps the legacy external symbol and argument types for any caller not using
! the module.
subroutine RDBBDO()
  use RDBBDO_MOD, only: RDBBDO_CHECKED => RDBBDO
  implicit none
  call RDBBDO_CHECKED()
  return
end subroutine RDBBDO
