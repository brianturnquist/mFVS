!===========================!
!   dispatch : r6crwd_ext   !
!===========================!
! DISPATCH $Id$
! External compatibility wrapper for R6CRWD_MOD's R6CRWD (MOD12 + SP10). It
! keeps the legacy external symbol and argument types for callers outside the
! model and for callers not using the module. It is kept apart from the module
! so that no file uses a module it defines.
subroutine R6CRWD(ISPC,D,H,CRWDTH)
  use R6CRWD_MOD, only: R6CRWD_CHECKED => R6CRWD
  implicit none
  integer :: ISPC
  real :: D
  real :: H
  real :: CRWDTH
  call R6CRWD_CHECKED(ISPC,D,H,CRWDTH)
  return
end subroutine R6CRWD
