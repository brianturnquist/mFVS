!=======================================!
!   Check maximum stand density index   !
!=======================================!
! BASE $Id$
! External compatibility wrappers for SDICHK_MOD's SDICHK (MOD13c). It keeps
! the legacy external symbol and argument types for API clients and any caller
! not yet using the module.

subroutine SDICHK()
  use SDICHK_MOD, only: SDICHK_CHECKED => SDICHK
  implicit none
  call SDICHK_CHECKED()
  return
end subroutine SDICHK
