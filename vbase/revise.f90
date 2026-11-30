!====================!
!   vbase : revise   !
!====================!
! External compatibility wrapper for REVISE_MOD's REVISE (MOD10a). It keeps
! the legacy external symbol and argument types for API clients and any caller
! not yet using the module.
subroutine REVISE(VAR,REV)
  use REVISE_MOD, only: REVISE_CHECKED => REVISE
  implicit none
  character(len=2) :: VAR
  character(len=10) :: REV
  call REVISE_CHECKED(VAR,REV)
  return
end subroutine REVISE
