!=============================!
!   canada/newmist : dmothr   !
!=============================!
! CANADA-NEWMIST $Id$
! External compatibility wrapper for DMOTHR_MOD's DMOTHR (SP08 + MOD14). It
! keeps the legacy external symbol and argument types for any caller not using
! the module.
subroutine DMOTHR(SP)
  use DMOTHR_MOD, only: DMOTHR_CHECKED => DMOTHR
  implicit none
  integer :: SP
  call DMOTHR_CHECKED(SP)
  return
end subroutine DMOTHR
