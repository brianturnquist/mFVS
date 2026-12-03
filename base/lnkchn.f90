!==========================!
!   Link activity chains   !
!==========================!
! BASE $Id$
! External compatibility wrappers for LNKCHN_MOD's LNKCHN (MOD13b). It keeps
! the legacy external symbol and argument types for API clients and any caller
! not yet using the module.

subroutine LNKCHN(ITREE)
  use LNKCHN_MOD, only: LNKCHN_CHECKED => LNKCHN
  implicit none
  integer :: ITREE
  call LNKCHN_CHECKED(ITREE)
  return
end subroutine LNKCHN
