!=======================================!
!   Load model values for expressions   !
!=======================================!
! BASE $Id$
! External compatibility wrapper for EVLDX_MOD's EVLDX (MOD11b). It keeps the
! legacy external symbol and argument types for API clients and any caller not
! yet using the module.
subroutine EVLDX(XLDREG,NXLDX,INSTR,IRC)
  use EVLDX_MOD, only: EVLDX_CHECKED => EVLDX
  implicit none
  real    :: XLDREG(NXLDX)
  integer :: NXLDX,INSTR,IRC
  call EVLDX_CHECKED(XLDREG,NXLDX,INSTR,IRC)
  return
end subroutine EVLDX
