!===============================================!
!   Open files with platform specific options   !
!===============================================!
! BASE $Id$
! External compatibility wrapper for MYOPEN_MOD's MYOPEN (MOD10a). It keeps
! the legacy external symbol and argument types for API clients and any caller
! not yet using the module.
subroutine MYOPEN(IUNIT,CNAME,ISTAT,IRECL,IZNUL,IFORM,IACC,ICNTRL,KODE)
  use MYOPEN_MOD, only: MYOPEN_CHECKED => MYOPEN
  implicit none
  integer :: IUNIT,ISTAT,IRECL,IZNUL,IFORM,IACC,ICNTRL,KODE
  character(len=*) :: CNAME
  call MYOPEN_CHECKED(IUNIT,CNAME,ISTAT,IRECL,IZNUL,IFORM,IACC,ICNTRL,KODE)
  return
end subroutine MYOPEN
