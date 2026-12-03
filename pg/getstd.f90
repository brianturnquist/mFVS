!=================!
!   pg : getstd   !
!=================!
! PG $Id$
! External compatibility wrappers for GETSTD_MOD's GETSTD (MOD13g). It keeps
! the legacy external symbol and argument types for API clients and any caller
! not yet using the module.

subroutine GETSTD()
  use GETSTD_MOD, only: GETSTD_CHECKED => GETSTD
  implicit none
  call GETSTD_CHECKED()
  return
end subroutine GETSTD
