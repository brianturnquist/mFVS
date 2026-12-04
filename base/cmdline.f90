!==============================================!
!   Handle command line and restart controls   !
!==============================================!
! BASE $Id$

  !     This is a collection of routines that provide an interface to
  !     elements of the FVS command line parameters, including the stop/
  !     restart facilities. These routines are most useful with the shared
  !     library version of FVS but they are also called from within FVS.

  !     Note that not all of the routines are designed to be part of the API

  !     Created in 2011 and 2012 by Nick Crookston, RMRS-Moscow
  !     In 2019 additional interface routines were added to allow for C functions
  !     that are part of the API to call fortran functions with character strings.
  !     The fortran routines that can be called by C have an upper case C added to
  !     the routine name. See apisubsc.c for the C functions that are used to call
  !     the fortran routines. Only routines with character data have both languages.

#ifdef CMPgcc
subroutine fvsSetCmdLineC(theCmdLine,lenCL,IRTNCD) &
     & bind(c, name = "fvsSetCmdLineC")
  use FVS_CONTROL_MOD, only: fvsSetCmdLine
  use iso_c_binding
  implicit none

  ! Variables
  integer(c_int),bind(c) :: lenCL,IRTNCD
  character(c_char),dimension(255),bind(c) :: theCmdLine

  integer :: i
  character(len=255) :: passCmdLine

  if (lenCL < 0 .or. lenCL > len(passCmdLine)) then
     IRTNCD = 4
     return
  end if
  do i = 1,lenCL
     passCmdLine(i:i) = theCmdLine(i)
  end do
  call fvsSetCmdLine(passCmdLine,lenCL,IRTNCD)
  return
end subroutine fvsSetCmdLineC
#endif

subroutine fvsSetCmdLine(theCmdLine,lenCL,IRTNCD)
  use FVS_CONTROL_MOD, only: fvsSetCmdLine_CHECKED => fvsSetCmdLine
  implicit none

!DEC$ ATTRIBUTES DLLEXPORT,C,DECORATE :: FVSSETCMDLINE
!DEC$ ATTRIBUTES ALIAS : 'FVSSETCMDLINE' :: FVSSETCMDLINE
!DEC$ ATTRIBUTES REFERENCE :: theCmdLine,lenCL,IRTNCD

  ! Variables
  integer :: lenCL,IRTNCD
  character(len=lenCL) :: theCmdLine

  call fvsSetCmdLine_CHECKED(theCmdLine,lenCL,IRTNCD)
end subroutine fvsSetCmdLine

block data setglblcntl
  ! Common blocks
  include "GLBLCNTL.f90"
  data fvsRtnCode/-1/
end block data setglblcntl

subroutine fvsGetStoppointCodes (spptcd,spptyr)
  use CMDLINE_MOD, only: fvsGetStoppointCodes_CHECKED => fvsGetStoppointCodes
  implicit none

!DEC$ ATTRIBUTES DLLEXPORT,C,DECORATE :: FVSGETSTOPPOINTCODES
!DEC$ ATTRIBUTES ALIAS : 'FVSGETSTOPPOINTCODES' :: FVSGETSTOPPOINTCODES
!DEC$ ATTRIBUTES REFERENCE :: spptcd,spptyr

  ! Variables
  integer :: spptcd,spptyr

  call fvsGetStoppointCodes_CHECKED(spptcd,spptyr)
end subroutine fvsGetStoppointCodes

subroutine fvsSetStoppointCodes (spptcd,spptyr)
  use CMDLINE_MOD, only: fvsSetStoppointCodes_CHECKED => fvsSetStoppointCodes
  implicit none

!DEC$ ATTRIBUTES DLLEXPORT,C,DECORATE :: FVSSETSTOPPOINTCODES
!DEC$ ATTRIBUTES ALIAS : 'FVSSETSTOPPOINTCODES' :: FVSSETSTOPPOINTCODES
!DEC$ ATTRIBUTES REFERENCE :: spptcd,spptyr

  ! Variables
  integer :: spptcd,spptyr

  call fvsSetStoppointCodes_CHECKED(spptcd,spptyr)
end subroutine fvsSetStoppointCodes

subroutine fvsGetRestartCode (restrtcd)
  use CMDLINE_MOD, only: fvsGetRestartCode_CHECKED => fvsGetRestartCode
  implicit none

!DEC$ ATTRIBUTES DLLEXPORT,C,DECORATE :: FVSGETRESTARTCODE
!DEC$ ATTRIBUTES ALIAS : 'FVSGETRESTARTCODE' :: FVSGETRESTARTCODE
!DEC$ ATTRIBUTES REFERENCE :: restrtcd

  ! Variables
  integer :: restrtcd

  call fvsGetRestartCode_CHECKED(restrtcd)
end subroutine fvsGetRestartCode

subroutine clearrestartcode()
  use CMDLINE_MOD, only: clearrestartcode_CHECKED => clearrestartcode
  implicit none

  call clearrestartcode_CHECKED()
end subroutine clearrestartcode

subroutine fvsRestart (restrtcd)
  use FVS_CONTROL_MOD, only: fvsRestart_CHECKED => fvsRestart
  implicit none

  ! Variables
  integer :: restrtcd

  call fvsRestart_CHECKED(restrtcd)
end subroutine fvsRestart

subroutine fvsRestartLastStand(restrtcd)
  use FVS_CONTROL_MOD, only: fvsRestartLastStand_CHECKED => fvsRestartLastStand
  implicit none

!DEC$ ATTRIBUTES DLLEXPORT,C,DECORATE :: FVSRESTARTLASTSTAND
!DEC$ ATTRIBUTES ALIAS:'FVSRESTARTLASTSTAND' :: FVSRESTARTLASTSTAND
!DEC$ ATTRIBUTES REFERENCE :: restrtcd

  ! Variables
  integer :: restrtcd

  call fvsRestartLastStand_CHECKED(restrtcd)
end subroutine fvsRestartLastStand

subroutine fvsGetKeywordFileName (fn,mxch,nch)
  use CMDLINE_MOD, only: fvsGetKeywordFileName_CHECKED => fvsGetKeywordFileName
  implicit none

!DEC$ ATTRIBUTES DLLEXPORT,C,DECORATE :: FVSGETKEYWORDFILENAME
!DEC$ ATTRIBUTES ALIAS:'FVSGETKEYWORDFILENAME' :: FVSGETKEYWORDFILENAME
!DEC$ ATTRIBUTES REFERENCE :: fn,mxch,nch

  ! Variables
  integer :: mxch,nch
  character(mxch) :: fn

  call fvsGetKeywordFileName_CHECKED(fn,mxch,nch)
end subroutine fvsGetKeywordFileName

subroutine fvsSetRtnCode (rtnCode)
  use CMDLINE_MOD, only: fvsSetRtnCode_CHECKED => fvsSetRtnCode
  implicit none

!DEC$ ATTRIBUTES DLLEXPORT,C,DECORATE :: FVSSETRTNCODE
!DEC$ ATTRIBUTES ALIAS : 'FVSSETRTNCODE' :: FVSSETRTNCODE
!DEC$ ATTRIBUTES REFERENCE :: rtnCode

  ! Variables
  integer :: rtnCode

  call fvsSetRtnCode_CHECKED(rtnCode)
end subroutine fvsSetRtnCode

subroutine fvsGetRtnCode (rtnCode)
  use CMDLINE_MOD, only: fvsGetRtnCode_CHECKED => fvsGetRtnCode
  implicit none

!DEC$ ATTRIBUTES DLLEXPORT,C,DECORATE :: FVSGETRTNCODE
!DEC$ ATTRIBUTES ALIAS : 'FVSGETRTNCODE' :: FVSGETRTNCODE
!DEC$ ATTRIBUTES REFERENCE :: rtnCode

  ! Variables
  integer :: rtnCode

  call fvsGetRtnCode_CHECKED(rtnCode)
end subroutine fvsGetRtnCode

subroutine fvsStopPoint (LOCODE,ISTOPDONE)
  use FVS_CONTROL_MOD, only: fvsStopPoint_CHECKED => fvsStopPoint
  implicit none

  ! Variables
  integer :: LOCODE,ISTOPDONE

  call fvsStopPoint_CHECKED(LOCODE,ISTOPDONE)
end subroutine fvsStopPoint

subroutine getAmStopping(ISTOPDONE)
  use FVS_CONTROL_MOD, only: getAmStopping_CHECKED => getAmStopping
  implicit none

  ! Variables
  integer :: ISTOPDONE

  call getAmStopping_CHECKED(ISTOPDONE)
end subroutine getAmStopping
