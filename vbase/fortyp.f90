!====================!
!   vbase : fortyp   !
!====================!
! VBASE $Id$
! External compatibility wrappers for FORTYP_MOD's FORTYP (MOD13c). It keeps
! the legacy external symbol and argument types for API clients and any caller
! not yet using the module.

subroutine FORTYP(IXF,SDIFIA)
  use FORTYP_MOD, only: FORTYP_CHECKED => FORTYP
  implicit none
  integer :: IXF
  real :: SDIFIA
  call FORTYP_CHECKED(IXF,SDIFIA)
  return
end subroutine FORTYP
