!====================!
!   vbase : prtrls   !
!====================!
! VBASE $Id$
! External compatibility wrappers for PRTRLS_MOD's PRTRLS (MOD13e). It keeps
! the legacy external symbol and argument types for API clients and any caller
! not yet using the module.

subroutine PRTRLS(IWHO)
  use PRTRLS_MOD, only: PRTRLS_CHECKED => PRTRLS
  implicit none
  integer :: IWHO
  call PRTRLS_CHECKED(IWHO)
  return
end subroutine PRTRLS
