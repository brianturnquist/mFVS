!=================!
!   rd : rddbug   !
!=================!
! RD $Id$
! External compatibility wrapper for RDDBUG_MOD's RDDBUG (SP08 + MOD14). It
! keeps the legacy external symbol and argument types for any caller not using
! the module.
subroutine RDDBUG(ICODE)
  use RDDBUG_MOD, only: RDDBUG_CHECKED => RDDBUG
  implicit none
  integer :: ICODE
  call RDDBUG_CHECKED(ICODE)
  return
end subroutine RDDBUG
