!==================!
!   vbase : cuts   !
!==================!
! VBASE $Id$
! External compatibility wrappers for CUTS_MOD's CUTS (MOD13f). It keeps the
! legacy external symbol and argument types for API clients and any caller not
! yet using the module.

subroutine CUTS()
  use CUTS_MOD, only: CUTS_CHECKED => CUTS
  implicit none
  call CUTS_CHECKED()
  return
end subroutine CUTS
