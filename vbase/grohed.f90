!===================================!
!   Write the model output header   !
!===================================!
! VBASE $Id$
! External compatibility wrappers for GROHED_MOD's GROHED (MOD13c). It keeps
! the legacy external symbol and argument types for API clients and any caller
! not yet using the module.

subroutine GROHED(IUNIT)
  use GROHED_MOD, only: GROHED_CHECKED => GROHED
  implicit none
  integer :: IUNIT
  call GROHED_CHECKED(IUNIT)
  return
end subroutine GROHED
