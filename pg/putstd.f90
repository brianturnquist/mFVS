!=================!
!   pg : putstd   !
!=================!
! PG $Id$
! External compatibility wrappers for PUTSTD_MOD's PUTSTD (MOD13g). It keeps
! the legacy external symbol and argument types for API clients and any caller
! not yet using the module.

subroutine PUTSTD()
  use PUTSTD_MOD, only: PUTSTD_CHECKED => PUTSTD
  implicit none
  call PUTSTD_CHECKED()
  return
end subroutine PUTSTD
