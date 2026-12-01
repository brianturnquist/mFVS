!=================!
!   rd : rdsadd   !
!=================!
! RD $Id$
! External compatibility wrapper for RDSADD_MOD's RDSADD (SP08 + MOD14). It
! keeps the legacy external symbol and argument types for any caller not using
! the module.
subroutine RDSADD(I,TP)
  use RDSADD_MOD, only: RDSADD_CHECKED => RDSADD
  implicit none
  integer :: I
  real :: TP
  call RDSADD_CHECKED(I,TP)
  return
end subroutine RDSADD
