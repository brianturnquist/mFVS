!========================!
!   volume : fvsoldgro   !
!========================!
! VOLUME $Id$
! External compatibility wrappers for FVSOLDGRO_MOD's FVSOLDGRO, PROF1
! (MOD12f). They keep the legacy external symbol and argument types for any
! caller not using the module.
subroutine FVSOLDGRO(ISPC,VN,D,H,BBFV)
  use FVSOLDGRO_MOD, only: FVSOLDGRO_CHECKED => FVSOLDGRO
  implicit none
  integer :: ISPC
  real :: VN
  real :: D
  real :: H
  real :: BBFV
  call FVSOLDGRO_CHECKED(ISPC,VN,D,H,BBFV)
  return
end subroutine FVSOLDGRO
function PROF1(R,D,H)
  use FVSOLDGRO_MOD, only: PROF1_CHECKED => PROF1
  implicit none
  real :: R
  real :: D
  real :: H
  real :: PROF1
  PROF1 = PROF1_CHECKED(R,D,H)
  return
end function PROF1
