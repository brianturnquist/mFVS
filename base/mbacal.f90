!=============================================!
!   Identify the site species by basal area   !
!=============================================!
! BASE $Id$
! External compatibility wrappers for MBACAL_MOD's MBACAL (MOD13c). It keeps
! the legacy external symbol and argument types for API clients and any caller
! not yet using the module.

subroutine MBACAL()
  use MBACAL_MOD, only: MBACAL_CHECKED => MBACAL
  implicit none
  call MBACAL_CHECKED()
  return
end subroutine MBACAL
