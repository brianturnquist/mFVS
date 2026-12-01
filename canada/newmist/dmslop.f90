!=============================!
!   canada/newmist : dmslop   !
!=============================!
! CANADA-NEWMIST $Id$
! External compatibility wrapper for DMSLOP_MOD's DMSLOP (SP08 + MOD14). It
! keeps the legacy external symbol and argument types for any caller not using
! the module.
subroutine DMSLOP(DSTNCE,OFFSET)
  use DMSLOP_MOD, only: DMSLOP_CHECKED => DMSLOP
  implicit none
  integer :: DSTNCE
  integer :: OFFSET
  call DMSLOP_CHECKED(DSTNCE,OFFSET)
  return
end subroutine DMSLOP
