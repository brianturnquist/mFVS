!============================================!
!   Process tree damage and severity codes   !
!============================================!
! BASE $Id$
! External compatibility wrappers for DAMPRO_MOD's DAMPRO (MOD13c). It keeps
! the legacy external symbol and argument types for API clients and any caller
! not yet using the module.

subroutine DAMPRO()
  use DAMPRO_MOD, only: DAMPRO_CHECKED => DAMPRO
  implicit none
  call DAMPRO_CHECKED()
  return
end subroutine DAMPRO
