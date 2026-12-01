!======================!
!   vvolume : twigbf   !
!======================!
! VBASE $Id: twigbf.f 2450 2018-07-11 17:28:41Z gedixon $
! External compatibility wrapper for TWIGBF_MOD's TWIGBF (MOD12f). It keeps
! the legacy external symbol and argument types for any caller not using the
! module.
subroutine TWIGBF(ISPC,H,D,VMAX,BBFV)
  use TWIGBF_MOD, only: TWIGBF_CHECKED => TWIGBF
  implicit none
  integer :: ISPC
  real :: H
  real :: D
  real :: VMAX
  real :: BBFV
  call TWIGBF_CHECKED(ISPC,H,D,VMAX,BBFV)
  return
end subroutine TWIGBF
