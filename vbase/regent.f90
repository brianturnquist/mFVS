!===============================!
!   Compute small tree growth   !
!===============================!
! VBASE $Id$
! External compatibility wrappers for REGENT_MOD's REGENT and REGCON (MOD13f).
! They keep the legacy external symbols and argument types for API clients and
! any caller not yet using the module.

subroutine REGENT(LESTB,ITRNIN)
  use REGENT_MOD, only: REGENT_CHECKED => REGENT
  implicit none
  logical :: LESTB
  integer :: ITRNIN
  call REGENT_CHECKED(LESTB,ITRNIN)
  return
end subroutine REGENT

subroutine REGCON()
  use REGENT_MOD, only: REGCON_CHECKED => REGCON
  implicit none
  call REGCON_CHECKED()
  return
end subroutine REGCON
