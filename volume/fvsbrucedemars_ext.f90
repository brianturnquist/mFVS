!=============================!
!   volume : fvsbrucedemars   !
!=============================!
! VOLUME $Id$
! External compatibility wrapper for FVSBRUCEDEMARS_MOD's FVSBRUCEDEMARS
! (MOD12f). It keeps the legacy external symbol and argument types for any
! caller not using the module.
subroutine FVSBRUCEDEMARS(VN,VM,VMAX,D,H,ISPC,BARK,LCONE,CTKFLG)
  use FVSBRUCEDEMARS_MOD, only: FVSBRUCEDEMARS_CHECKED => FVSBRUCEDEMARS
  implicit none
  real :: VN
  real :: VM
  real :: VMAX
  real :: D
  real :: H
  integer :: ISPC
  real :: BARK
  logical :: LCONE
  logical :: CTKFLG
  call FVSBRUCEDEMARS_CHECKED(VN,VM,VMAX,D,H,ISPC,BARK,LCONE,CTKFLG)
  return
end subroutine FVSBRUCEDEMARS
