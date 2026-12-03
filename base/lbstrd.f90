!=====================!
!   Read label sets   !
!=====================!
! BASE $Id$
! External compatibility wrappers for LBSTRD_MOD's LBSTRD (MOD13b). It keeps
! the legacy external symbol and argument types for API clients and any caller
! not yet using the module.

subroutine LBSTRD(IREAD,LENSET,SET,IRECNT,RECORD,KODE,WRK1,WRK2)
  use LBSTRD_MOD, only: LBSTRD_CHECKED => LBSTRD
  implicit none
  integer :: IREAD
  integer :: LENSET
  character(len=250) :: SET
  integer :: IRECNT
  character(len=*) :: RECORD
  integer :: KODE
  character(len=250) :: WRK1
  character(len=250) :: WRK2
  call LBSTRD_CHECKED(IREAD,LENSET,SET,IRECNT,RECORD,KODE,WRK1,WRK2)
  return
end subroutine LBSTRD
