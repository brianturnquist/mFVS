!==========================!
!   volume : fvshannbare   !
!==========================!
! VOLUME $Id$
! External compatibility wrappers for FVSHANNBARE_MOD's FVSHANNBARE,
! HANNBAREBF (MOD12f). They keep the legacy external symbol and argument types
! for any caller not using the module.
subroutine FVSHANNBARE(VN,VM,VMAX,ISPC,D,H,CTKFLG)
  use FVSHANNBARE_MOD, only: FVSHANNBARE_CHECKED => FVSHANNBARE
  implicit none
  real :: VN
  real :: VM
  real :: VMAX
  integer :: ISPC
  real :: D
  real :: H
  logical :: CTKFLG
  call FVSHANNBARE_CHECKED(VN,VM,VMAX,ISPC,D,H,CTKFLG)
  return
end subroutine FVSHANNBARE
subroutine HANNBAREBF(BBFV,ISPC,D,H,VMAX,BTKFLG)
  use FVSHANNBARE_MOD, only: HANNBAREBF_CHECKED => HANNBAREBF
  implicit none
  real :: BBFV
  integer :: ISPC
  real :: D
  real :: H
  real :: VMAX
  logical :: BTKFLG
  call HANNBAREBF_CHECKED(BBFV,ISPC,D,H,VMAX,BTKFLG)
  return
end subroutine HANNBAREBF
