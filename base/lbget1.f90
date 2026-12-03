!============================!
!   Read label set members   !
!============================!
! BASE $Id$
! External compatibility wrappers for LBGET1_MOD's LBGET1 (MOD13b). It keeps
! the legacy external symbol and argument types for API clients and any caller
! not yet using the module.

subroutine LBGET1(IREAD,IRECNT,RECORD,IRPS,LENMEM,MEM,KIND,KODE)
  use LBGET1_MOD, only: LBGET1_CHECKED => LBGET1
  implicit none
  integer :: IREAD
  integer :: IRECNT
  character(len=*) :: RECORD
  integer :: IRPS
  integer :: LENMEM
  character(len=250) :: MEM
  integer :: KIND
  integer :: KODE
  call LBGET1_CHECKED(IREAD,IRECNT,RECORD,IRPS,LENMEM,MEM,KIND,KODE)
  return
end subroutine LBGET1
