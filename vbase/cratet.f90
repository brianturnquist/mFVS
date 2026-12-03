!=========================================!
!   Calibrate tree growth relationships   !
!=========================================!
! VBASE $Id$
! External compatibility wrappers for CRATET_MOD's CRATET (MOD13f). It keeps
! the legacy external symbol and argument types for API clients and any caller
! not yet using the module.

subroutine CRATET()
  use CRATET_MOD, only: CRATET_CHECKED => CRATET
  implicit none
  call CRATET_CHECKED()
  return
end subroutine CRATET
