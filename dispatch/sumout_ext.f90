!===========================!
!   dispatch : sumout_ext   !
!===========================!
! DISPATCH $Id$
! External compatibility wrapper for SUMOUT_MOD's SUMOUT (MOD12 + SP10). It
! keeps the legacy external symbol and argument types for callers outside the
! model and for callers not using the module. It is kept apart from the module
! so that no file uses a module it defines.
subroutine SUMOUT(IOSUM,I20,ICALLF,JOPRT,JSTND2,JSUM2,LENG,MGMID,NPLT,SAMWT,ITITLE,IPTINV)
  use SUMOUT_MOD, only: SUMOUT_CHECKED => SUMOUT
  implicit none
  integer*4 :: IOSUM(I20,LENG)
  integer :: I20
  integer :: ICALLF
  integer :: JOPRT
  integer :: JSTND2
  integer :: JSUM2
  integer :: LENG
  character(len=4) :: MGMID
  character(len=26) :: NPLT
  real :: SAMWT
  character(len=72) :: ITITLE
  integer*4 :: IPTINV
  call SUMOUT_CHECKED(IOSUM,I20,ICALLF,JOPRT,JSTND2,JSUM2,LENG,MGMID,NPLT,SAMWT,ITITLE,IPTINV)
  return
end subroutine SUMOUT
