!=============================!
!   canada/newmist : dmmtrx   !
!=============================!
! CANADA-NEWMIST $Id$
! External compatibility wrapper for DMMTRX_MOD's DMMTRX (SP08 + MOD14). It
! keeps the legacy external symbol and argument types for any caller not using
! the module.
subroutine DMMTRX()
  use DMMTRX_MOD, only: DMMTRX_CHECKED => DMMTRX
  implicit none
  call DMMTRX_CHECKED()
  return
end subroutine DMMTRX
