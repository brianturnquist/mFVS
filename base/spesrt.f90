!===================================!
!   Realign species order indices   !
!===================================!
! BASE $Id$
! External compatibility wrappers for SPESRT_MOD's SPESRT (MOD13c). It keeps
! the legacy external symbol and argument types for API clients and any caller
! not yet using the module.

subroutine SPESRT()
  use SPESRT_MOD, only: SPESRT_CHECKED => SPESRT
  implicit none
  call SPESRT_CHECKED()
  return
end subroutine SPESRT
