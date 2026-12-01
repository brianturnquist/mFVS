!==================!
!   vws : r5crwd   !
!==================!
! VWS $Id$
! External compatibility wrapper for R5CRWD_MOD's R5CRWD (MOD12f). It keeps
! the legacy external symbol and argument types for any caller not using the
! module.
subroutine R5CRWD(ISPC,D,H,CRWDTH)
  use R5CRWD_MOD, only: R5CRWD_CHECKED => R5CRWD
  implicit none
  integer :: ISPC
  real :: D
  real :: H
  real :: CRWDTH
  call R5CRWD_CHECKED(ISPC,D,H,CRWDTH)
  return
end subroutine R5CRWD
