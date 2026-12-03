!================================!
!   Check label set membership   !
!================================!
! BASE $Id$
  ! Variables
! External compatibility wrappers for LBMEMR_MOD's LBMEMR (MOD13b). It keeps
! the legacy external symbol and argument types for API clients and any caller
! not yet using the module.

function LBMEMR(LENMEM,MEM,LENSET,SET)
  use LBMEMR_MOD, only: LBMEMR_CHECKED => LBMEMR
  implicit none
  integer :: LENMEM
  character(len=250) :: MEM
  integer :: LENSET
  character(len=250) :: SET
  logical :: LBMEMR
  LBMEMR = LBMEMR_CHECKED(LENMEM,MEM,LENSET,SET)
  return
end function LBMEMR
