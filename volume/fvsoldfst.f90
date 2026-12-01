!========================!
!   volume : fvsoldfst   !
!========================!
! VOLUME $Id$
! External compatibility wrapper for FVSOLDFST_MOD's FVSOLDFST (MOD12f). It
! keeps the legacy external symbol and argument types for any caller not using
! the module.
subroutine FVSOLDFST(ISPC,VN,D,H)
  use FVSOLDFST_MOD, only: FVSOLDFST_CHECKED => FVSOLDFST
  implicit none
  integer :: ISPC
  real :: VN
  real :: D
  real :: H
  call FVSOLDFST_CHECKED(ISPC,VN,D,H)
  return
end subroutine FVSOLDFST
