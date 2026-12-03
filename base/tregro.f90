!===================================!
!   Coordinate tree growth cycles   !
!===================================!
! BASE $Id$
! External compatibility wrappers for TREGRO_MOD's TREGRO (MOD13f). It keeps
! the legacy external symbol and argument types for API clients and any caller
! not yet using the module.

subroutine TREGRO()
  use TREGRO_MOD, only: TREGRO_CHECKED => TREGRO
  implicit none
  call TREGRO_CHECKED()
  return
end subroutine TREGRO
