!===========================!
!   vbase : setcubicdflts   !
!===========================!
! External compatibility wrappers for SETCUBICDFLTS_MOD's SETCUBICDFLTS
! (MOD13c). It keeps the legacy external symbol and argument types for API
! clients and any caller not yet using the module.

subroutine SETCUBICDFLTS()
  use SETCUBICDFLTS_MOD, only: SETCUBICDFLTS_CHECKED => SETCUBICDFLTS
  implicit none
  call SETCUBICDFLTS_CHECKED()
  return
end subroutine SETCUBICDFLTS
