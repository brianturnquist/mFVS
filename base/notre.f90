!==============================================!
!   Compute trees represented by each record   !
!==============================================!
! BASE $Id$
! External compatibility wrappers for NOTRE_MOD's NOTRE (MOD13c). It keeps the
! legacy external symbol and argument types for API clients and any caller not
! yet using the module.

subroutine NOTRE()
  use NOTRE_MOD, only: NOTRE_CHECKED => NOTRE
  implicit none
  call NOTRE_CHECKED()
  return
end subroutine NOTRE
