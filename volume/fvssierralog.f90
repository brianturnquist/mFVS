!===========================!
!   volume : fvssierralog   !
!===========================!
! VOLUME $Id$
! External compatibility wrapper for FVSSIERRALOG_MOD's FVSSIERRALOG (MOD12f).
! It keeps the legacy external symbol and argument types for any caller not
! using the module.
subroutine FVSSIERRALOG(VN,VM,VMAX,ISPC,D,H,BARK,LCONE,CTKFLG)
  use FVSSIERRALOG_MOD, only: FVSSIERRALOG_CHECKED => FVSSIERRALOG
  implicit none
  real :: VN
  real :: VM
  real :: VMAX
  integer :: ISPC
  real :: D
  real :: H
  real :: BARK
  logical :: LCONE
  logical :: CTKFLG
  call FVSSIERRALOG_CHECKED(VN,VM,VMAX,ISPC,D,H,BARK,LCONE,CTKFLG)
  return
end subroutine FVSSIERRALOG
