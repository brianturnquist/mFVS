!=======================================!
!   Compute tree growth and mortality   !
!=======================================!
! BASE $Id$
! External compatibility wrappers for GRINCR_MOD's GRINCR (MOD13f). It keeps
! the legacy external symbol and argument types for API clients and any caller
! not yet using the module.

subroutine GRINCR(DEBUG,IPMODI,LTMGO,LMPBGO,LDFBGO,LBWEGO,LCVATV)
  use GRINCR_MOD, only: GRINCR_CHECKED => GRINCR
  implicit none
  logical :: DEBUG
  integer :: IPMODI
  logical :: LTMGO
  logical :: LMPBGO
  logical :: LDFBGO
  logical :: LBWEGO
  logical :: LCVATV
  call GRINCR_CHECKED(DEBUG,IPMODI,LTMGO,LMPBGO,LDFBGO,LBWEGO,LCVATV)
  return
end subroutine GRINCR
