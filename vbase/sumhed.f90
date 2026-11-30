!====================!
!   vbase : sumhed   !
!====================!
! VBASE $Id$
! External compatibility wrapper for SUMHED_MOD's SUMHED (MOD11c). It keeps
! the legacy external symbol and argument types for API clients and any caller
! not yet using the module.
subroutine SUMHED
  use SUMHED_MOD, only: SUMHED_CHECKED => SUMHED
  implicit none
  call SUMHED_CHECKED
  return
end subroutine SUMHED
