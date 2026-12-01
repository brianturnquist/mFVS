!==========================!
!   dispatch : htdbh_ext   !
!==========================!
! DISPATCH $Id$
! External compatibility wrappers for HTDBH_MOD's HTDBH (SP08 + MOD14). It
! keeps the legacy external symbol and argument types for callers outside the
! model and for callers not using the module. It is kept apart from the module
! so that no file uses a module it defines.
subroutine HTDBH(IFOR,ISPC,D,H,MODE)
  use HTDBH_MOD, only: HTDBH_CHECKED => HTDBH
  implicit none
  integer :: IFOR
  integer :: ISPC
  real :: D
  real :: H
  integer :: MODE
  call HTDBH_CHECKED(IFOR,ISPC,D,H,MODE)
  return
end subroutine HTDBH
