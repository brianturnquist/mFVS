!===================================!
!   Sort activities within cycles   !
!===================================!
! BASE $Id$
! External compatibility wrappers for OPCSET_MOD's OPCSET (MOD13b). It keeps
! the legacy external symbol and argument types for API clients and any caller
! not yet using the module.

subroutine OPCSET(ICYC)
  use OPCSET_MOD, only: OPCSET_CHECKED => OPCSET
  implicit none
  integer :: ICYC
  call OPCSET_CHECKED(ICYC)
  return
end subroutine OPCSET
