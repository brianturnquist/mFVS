!=================================!
!   Stand visualization: SVGRND   !
!=================================!
! BASE $Id$
! External compatibility wrappers for SVGRND_MOD's SVGRND (MOD13d). It keeps
! the legacy external symbol and argument types for API clients and any caller
! not yet using the module.

subroutine SVGRND(NOUT,KYLAST,KYFRST,IFIREFLG)
  use SVGRND_MOD, only: SVGRND_CHECKED => SVGRND
  implicit none
  integer :: NOUT
  integer :: KYLAST
  integer :: KYFRST
  integer :: IFIREFLG
  call SVGRND_CHECKED(NOUT,KYLAST,KYFRST,IFIREFLG)
  return
end subroutine SVGRND
