!===================================!
!   Read user defined expressions   !
!===================================!
! BASE $Id$
! External compatibility wrapper for ALGEXP_MOD's ALGEXP (MOD11a). It keeps
! the legacy external symbol and argument types for API clients and any caller
! not yet using the module.
subroutine ALGEXP(CEXPRS,LENCEX,MXEXPR,CLEFT,LCLFT,RECORD,IRECNT,IREAD, &
     & JOSTND,IRC)
  use ALGEXP_MOD, only: ALGEXP_CHECKED => ALGEXP
  implicit none
  character(len=1) :: CEXPRS(MXEXPR)
  integer :: LENCEX,MXEXPR,LCLFT,IRECNT,IREAD,JOSTND,IRC
  character(len=20) :: CLEFT
  character(len=*) :: RECORD
  call ALGEXP_CHECKED(CEXPRS,LENCEX,MXEXPR,CLEFT,LCLFT,RECORD,IRECNT,IREAD,JOSTND,IRC)
  return
end subroutine ALGEXP
