!=============================!
!   canada/newmist : dmcycl   !
!=============================!
! CANADA-NEWMIST $Id$
! External compatibility wrapper for DMCYCL_MOD's DMCYCL (SP08 + MOD14). It
! keeps the legacy external symbol and argument types for any caller not using
! the module.
subroutine DMCYCL()
  use DMCYCL_MOD, only: DMCYCL_CHECKED => DMCYCL
  implicit none
  call DMCYCL_CHECKED()
  return
end subroutine DMCYCL
