!=============================!
!   Read input tree records   !
!=============================!
! BASE $Id$
! External compatibility wrapper for INTREE_MOD's INTREE (MOD11c). It keeps
! the legacy external symbol and argument types for API clients and any caller
! not yet using the module.
subroutine INTREE(RECORD,IRDPLV,ISDSP,SDLO,SDHI,LKECHO)
  use INTREE_MOD, only: INTREE_CHECKED => INTREE
  implicit none
  character(len=*) :: RECORD
  integer :: IRDPLV,ISDSP
  real    :: SDLO,SDHI
  logical :: LKECHO
  call INTREE_CHECKED(RECORD,IRDPLV,ISDSP,SDLO,SDHI,LKECHO)
  return
end subroutine INTREE
