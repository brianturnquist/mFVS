!=======================!
!   Update event ages   !
!=======================!
! BASE $Id$
! External compatibility wrapper for EVAGE_MOD's EVAGE (MOD11b). It keeps the
! legacy external symbol and argument types for API clients and any caller not
! yet using the module.
subroutine EVAGE(IDTE)
  use EVAGE_MOD, only: EVAGE_CHECKED => EVAGE
  implicit none
  integer :: IDTE
  call EVAGE_CHECKED(IDTE)
  return
end subroutine EVAGE
