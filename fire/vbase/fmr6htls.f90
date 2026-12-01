!===========================!
!   fire/vbase : fmr6htls   !
!===========================!
! FIRE-VBASE $Id$
! External compatibility wrapper for FMR6HTLS_MOD's FMR6HTLS (SP11 + MOD14). It
! keeps the legacy external symbol and argument types for any caller not using
! the module.
subroutine FMR6HTLS(KSP,X)
  use FMR6HTLS_MOD, only: FMR6HTLS_CHECKED => FMR6HTLS
  implicit none
  integer :: KSP
  real :: X
  call FMR6HTLS_CHECKED(KSP,X)
  return
end subroutine FMR6HTLS
