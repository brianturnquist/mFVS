!===============================!
!   Compile infix expressions   !
!===============================!
! BASE $Id$
! External compatibility wrapper for ALGCMP_MOD's ALGCMP (MOD11a). It keeps
! the legacy external symbol and argument types for API clients and any caller
! not yet using the module.
subroutine ALGCMP(IRC,LIF,CEXPRS,LENEX,JOSTND,LDEBUG,IBASCN,ISTACK, &
     & MXSTCK,IOPCOD,IOPS,MXOPS,CONSTS,ILCONS,ITCONS,MXCONS)
  use ALGCMP_MOD, only: ALGCMP_CHECKED => ALGCMP
  implicit none
  integer :: IRC,LENEX,JOSTND,IBASCN,ISTACK(MXSTCK),MXSTCK,IOPCOD(MXOPS),&
       & IOPS,MXOPS,ILCONS,ITCONS,MXCONS
  logical :: LIF,LDEBUG
  character(len=1) :: CEXPRS(LENEX)
  real    :: CONSTS(MXCONS)
  call ALGCMP_CHECKED(IRC,LIF,CEXPRS,LENEX,JOSTND,LDEBUG,IBASCN,ISTACK,MXSTCK,IOPCOD,IOPS,MXOPS,CONSTS,ILCONS,ITCONS,MXCONS)
  return
end subroutine ALGCMP
