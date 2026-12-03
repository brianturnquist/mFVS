!==========================!
!   Intersect label sets   !
!==========================!
! BASE $Id$
! External compatibility wrappers for LBINTR_MOD's LBINTR (MOD13b). It keeps
! the legacy external symbol and argument types for API clients and any caller
! not yet using the module.

subroutine LBINTR(LEN1,SET1,LEN2,SET2,LNINTR,INTRST,KODE)
  use LBINTR_MOD, only: LBINTR_CHECKED => LBINTR
  implicit none
  integer :: LEN1
  character(len=250) :: SET1
  integer :: LEN2
  character(len=250) :: SET2
  integer :: LNINTR
  character(len=250) :: INTRST
  integer :: KODE
  call LBINTR_CHECKED(LEN1,SET1,LEN2,SET2,LNINTR,INTRST,KODE)
  return
end subroutine LBINTR
