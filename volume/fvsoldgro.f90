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
