!==================================!
!   Form the union of label sets   !
!==================================!
! BASE $Id$
! External compatibility wrappers for LBUNIN_MOD's LBUNIN (MOD13b). It keeps
! the legacy external symbol and argument types for API clients and any caller
! not yet using the module.

subroutine LBUNIN(LEN1,SET1,LEN2,SET2,LNUNIN,UNION,KODE)
  use LBUNIN_MOD, only: LBUNIN_CHECKED => LBUNIN
  implicit none
  integer :: LEN1
  character(len=250) :: SET1
  integer :: LEN2
  character(len=250) :: SET2
  integer :: LNUNIN
  character(len=250) :: UNION
  integer :: KODE
  call LBUNIN_CHECKED(LEN1,SET1,LEN2,SET2,LNUNIN,UNION,KODE)
  return
end subroutine LBUNIN
