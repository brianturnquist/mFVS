!========================!
!   volume : fvsoldsec   !
!========================!
! VOLUME $Id$
! External compatibility wrapper for FVSOLDSEC_MOD's FVSOLDSEC (MOD12f). It
! keeps the legacy external symbol and argument types for any caller not using
! the module.
subroutine FVSOLDSEC(ISPC,VN,D,H)
  use FVSOLDSEC_MOD, only: FVSOLDSEC_CHECKED => FVSOLDSEC
  implicit none
  integer :: ISPC
  real :: VN
  real :: D
  real :: H
  call FVSOLDSEC_CHECKED(ISPC,VN,D,H)
  return
end subroutine FVSOLDSEC
