!===========================!
!   dispatch : bratio_ext   !
!===========================!
! DISPATCH $Id$
! External compatibility wrapper for BRATIO_MOD's BRATIO (MOD12 + SP10). It
! keeps the legacy external symbol and argument types for callers outside the
! model and for callers not using the module. It is kept apart from the module
! so that no file uses a module it defines.
function BRATIO(IS,D,H)
  use BRATIO_MOD, only: BRATIO_CHECKED => BRATIO
  implicit none
  integer :: IS
  real :: D
  real :: H
  real :: BRATIO
  BRATIO = BRATIO_CHECKED(IS,D,H)
  return
end function BRATIO
