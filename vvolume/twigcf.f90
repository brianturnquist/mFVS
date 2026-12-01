!======================!
!   vvolume : twigcf   !
!======================!
! LS $Id: twigcf.f 2450 2018-07-11 17:28:41Z gedixon $
! External compatibility wrapper for TWIGCF_MOD's TWIGCF (MOD12f). It keeps
! the legacy external symbol and argument types for any caller not using the
! module.
subroutine TWIGCF(ISPC,H,D,VN,VM,I)
  use TWIGCF_MOD, only: TWIGCF_CHECKED => TWIGCF
  implicit none
  integer :: ISPC
  real :: H
  real :: D
  real :: VN
  real :: VM
  integer :: I
  call TWIGCF_CHECKED(ISPC,H,D,VN,VM,I)
  return
end subroutine TWIGCF
