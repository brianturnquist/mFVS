!==================================================!
!   Checked command-line and restart controls       !
!==================================================!
! BASE $Id$
module CMDLINE_MOD
  use VARCFG_MOD, only: VARIANT_SELECTED, NORMALIZE_VARIANT, CFG_VARIANTCD, &
       &FVS_NO_VARIANT, FVS_VARIANT_CONFLICT
  implicit none
  private

  public :: fvsSetCmdLine, fvsGetStoppointCodes, fvsSetStoppointCodes
  public :: fvsGetRestartCode, clearrestartcode, fvsRestart
  public :: fvsRestartLastStand, fvsGetKeywordFileName, fvsSetRtnCode
  public :: fvsGetRtnCode, fvsStopPoint, getAmStopping

  !     The external adapters keep the original calling conventions.
  !     Both the Fortran and C paths use the same implementations.
contains

  subroutine fvsSetCmdLine(theCmdLine,lenCL,IRTNCD)
    use FVS_API_LINKS_MOD, only: FILCLOSE, GENRPT, FILOPN
    implicit none

    ! Common blocks
    include "GLBLCNTL.f90"


    ! Variables
    integer :: i,n,irtn,ieq,iend,lenCL,IRTNCD
    logical :: fstat
    character(len=256) :: arg
    character(len=lenCL) :: theCmdLine
    character(len=1024) :: cmdLcopy

    if (.not.VARIANT_SELECTED()) then
       IRTNCD = FVS_NO_VARIANT
       return
    end if

    if (lenCL > 0) then
       cmdLcopy = theCmdLine(:lenCL)
    else
       cmdLcopy = " "
       n = command_argument_count()
       i = 0
       do
          i = i+1
          if (i > n) exit
          call get_command_argument(i,arg,iend,irtn)
          if (irtn /= 0) exit
          if (i == 1) then
             cmdLcopy = arg(:iend) // " "
          else
             cmdLcopy = trim(cmdLcopy)// " " // arg(:iend)
          end if
       end do
       lenCL = len_trim(cmdLcopy)
    end if


    ! Check a variant option against the already selected default before
    ! clearing command state or opening a keyword, stop or restart file.
    if (.not.VARIANT_OPTION_MATCHES(cmdLcopy)) then
       IRTNCD = FVS_VARIANT_CONFLICT
       return
    end if

    !     make sure the files are closed if resetting with the cmdLine.
    !     (this is only done if a none-zero return or restart code is set)

    if (fvsRtnCode /= 0 .or. restartcode /= 0) call FILClose

    !     initialize the multiple report routine (this does not open a file)

    call genrpt

    keywordfile = " "
    maxStoppts = 7
    stopptfile = " "
    fvsRtnCode = 0
    restartcode = 0
    minorstopptcode = 0
    minorstopptyear = 0
    majorstopptcode = 0
    majorstopptyear = 0
    stopstatcd = 0
    originalRestartCode = 0
    readFilePos = -1
    oldstopyr = -1
    firstWrite = 1

    !     the file unit numbers also act as switches, if the are -1, then
    !     there is no attached file.

    jstash = -1
    jdstash = -1

    if (lenCL == 0) goto 100

    i = 1
    do
       if (i >= lenCL) exit
       i = index(cmdLcopy(i:),"--")+i-1
       if (i == 0) exit
       ieq = index(cmdLcopy(i:),"=")
       if (ieq == 0) exit
       ieq = ieq+i-1
       iend = index(cmdLcopy(ieq+1:)," ")
       if (iend == 0) then
          iend = lenCL
       else
          iend = iend+ieq-1
       end if
       select case (cmdLcopy(i:ieq))

       case ("--keywordfile=")
          keywordfile = cmdLcopy(ieq+1:iend)

       case ("--stoppoint=")
          stopptfile = cmdLcopy(ieq+1:iend)
          read (stopptfile,*) majorstopptcode,majorstopptyear
          if (majorstopptcode < -1) majorstopptcode = -1
          if (majorstopptcode > maxStoppts) majorstopptcode = maxStoppts
          ieq = index(stopptfile,",")
          stopptfile = stopptfile(ieq+1:)
          ieq = index(stopptfile,",")
          if (ieq == 0) stopptfile = " "
          stopptfile = stopptfile(ieq+1:)

          if (stopptfile == " ") stopptfile = "[none]"

       case ("--restart=")
          restartcode = 1
          if (ieq+1 <= iend) restartfile = cmdLcopy(ieq+1:iend)

       end select
       i = iend+1
    end do

    if (restartcode /= 0) then

       if (keywordfile /= " ") then
          print *,"Specifying a keyword file conflicts with", &
               & " using a restart file; keyword file is ignored."
          keywordfile = " "
       end if

       jdstash = 72
       inquire(unit = jdstash,opened = fstat)
       if (fstat) close(jdstash)
       inquire(file = restartfile(:len_trim(restartfile)),number = i)
       if (i > 0) close(i)
       open (unit = jdstash,form = "unformatted",status = "old",err = 30, &
            & access = "stream",file = restartfile(:len_trim(restartfile)))
       goto 40
       30 continue
       print *,"Restart open error on file=",trim(restartfile)
       fvsRtnCode = 1
       return
       40 continue
       read (jdstash,end = 42) restartcode,oldstopyr,i,keywordfile(:i)
       goto 43
       42 continue
       print *,"Premature end of data on file=",trim(restartfile)
       fvsRtnCode = 1
       return
       43 continue
       write (*,44) restartfile(:len_trim(restartfile)), &
            & oldstopyr,restartcode
       44 format (" Restarting from file=",A," Year=",I5, &
            & " Stop point code=",I2)

       !       store the last used restart code that was used to store all the stands.

       originalRestartCode = restartcode
       stopstatcd = 1

    end if
    if (majorstopptcode /= 0 .and. stopptfile /= "[none]") then
       jstash = 71
       inquire(unit = jstash,opened = fstat)
       if (fstat) close(jstash)
       inquire(file = stopptfile(:len_trim(stopptfile)),number = i)
       if (i > 0) close(i)
       open (unit = jstash,form = "unformatted",status = "replace",err = 10, &
            & access = "stream",file = stopptfile(:len_trim(stopptfile)))
       goto 20
       10 continue
       print *,"Stop point open error on file=",trim(stopptfile)
       fvsRtnCode = 1
       IRTNCD = fvsRtnCode
       return
       20 continue
       write (*,21) majorstopptcode, &
            & majorstopptyear," File= ",trim(stopptfile)
    else
       if (majorstopptcode /= 0) write (*,21) majorstopptcode, &
            & majorstopptyear," Will stop without saving data."
       21 format (" Stop point code=",I2," Year=",I5,A,A)
    end if

    100 continue

    !     open/reopen the keyword/output file.

    call filopn
    call fvsGetRtnCode(IRTNCD)
    if (IRTNCD.ne.0) return

    return
  end subroutine fvsSetCmdLine

  logical function VARIANT_OPTION_MATCHES(COMMAND)
    character(len=*), intent(in) :: COMMAND
    integer :: FIRST,LAST,START,WIDTH
    character(len=*), parameter :: WHITE = ' '//achar(9)

    VARIANT_OPTION_MATCHES = .false.
    START = 1
    do while (START <= len_trim(COMMAND))
       FIRST = verify(COMMAND(START:),WHITE)
       if (FIRST == 0) exit
       START = START+FIRST-1
       WIDTH = scan(COMMAND(START:),WHITE)-1
       if (WIDTH < 0) WIDTH = len_trim(COMMAND)-START+1
       LAST = START+WIDTH-1
       if (COMMAND(START:LAST) == '--variant') return
       if (index(COMMAND(START:LAST),'--variant=') == 1) then
          if (NORMALIZE_VARIANT(COMMAND(START+10:LAST)) /= CFG_VARIANTCD) return
       end if
       START = LAST+1
    end do
    VARIANT_OPTION_MATCHES = .true.
  end function VARIANT_OPTION_MATCHES

  subroutine fvsGetStoppointCodes (spptcd,spptyr)
    implicit none

    ! Common blocks
    include "GLBLCNTL.f90"


    ! Variables
    integer :: spptcd,spptyr
    if (.not.VARIANT_SELECTED()) then
       spptcd = -FVS_NO_VARIANT
       spptyr = -FVS_NO_VARIANT
       return
    end if

    spptcd = minorstopptcode
    spptyr = minorstopptyear
    return
  end subroutine fvsGetStoppointCodes

  subroutine fvsSetStoppointCodes (spptcd,spptyr)
    implicit none

    ! Common blocks
    include "GLBLCNTL.f90"


    ! Variables
    integer :: spptcd,spptyr
    if (.not.VARIANT_SELECTED()) return
    minorstopptcode = spptcd
    minorstopptyear = spptyr
    return
  end subroutine fvsSetStoppointCodes

  subroutine fvsGetRestartCode (restrtcd)
    implicit none

    ! Common blocks
    include "GLBLCNTL.f90"


    ! Variables
    integer :: restrtcd
    if (.not.VARIANT_SELECTED()) then
       restrtcd = -FVS_NO_VARIANT
       return
    end if

    if (fvsRtnCode == 0) then
       restrtcd = restartcode
    else
       restrtcd = 0
    end if
    return
    entry clearrestartcode
    if (.not.VARIANT_SELECTED()) return
    restartcode = 0
    return
  end subroutine fvsGetRestartCode

  subroutine fvsRestart (restrtcd)
    use FVS_API_LINKS_MOD, only: GETSTD
    implicit none

    ! Common blocks
    include "GLBLCNTL.f90"

    ! Variables
    integer :: restrtcd

    !     if the current return code is not zero, then no restart is reasonable.

    if (.not.VARIANT_SELECTED()) then
       restrtcd = -FVS_NO_VARIANT
       return
    end if

    if (fvsRtnCode /= 0) then
       restartcode = -1
       return
    end if

    select case (stopstatcd)
    case (0) ! no stopping was done
       restartcode = 0
    case (1,2) ! stopWithStore OR simulation end signal on the last stand

       if (jdstash /= -1) then
          inquire (unit = jdstash,pos = readFilePos) ! save position where stand is stored
          seekReadPos = readFilePos ! start reading form here.
          call getstd
          restartcode = -originalRestartCode ! signal return to caller
          stopstatcd = 4
       else ! stop with store without reloading
          stopstatcd = 0
          restartcode = 0 ! should force reading from the keyword file
       end if

    case (3) ! stopWithoutStore
       stopstatcd = 0
    case (4) ! stopWithStore, second call.
       stopstatcd = 0
       restartcode = originalRestartCode
    end select
    restrtcd = restartcode
    !c      print *,"at the end of fvsRestart, stopstatcd=",stopstatcd,
    !c     -        " restrtcd=",restrtcd
    return
  end subroutine fvsRestart

  subroutine fvsRestartLastStand(restrtcd)
    use FVS_API_LINKS_MOD, only: GETSTD
    implicit none

    ! Common blocks
    include "GLBLCNTL.f90"


    ! Variables
    integer :: restrtcd
    if (.not.VARIANT_SELECTED()) then
       restrtcd = -FVS_NO_VARIANT
       return
    end if

    if (readFilePos == -1) then
       call fvsSetRtnCode (1)
    else
       seekReadPos = readFilePos ! start reading form here.
       call getstd
        ! signal return to caller, will be reset when fvsRestart is called.
       restartcode = -1
       stopstatcd = 4
    end if
    restrtcd = fvsRtnCode
    return
  end subroutine fvsRestartLastStand

  subroutine fvsGetKeywordFileName (fn,mxch,nch)
    implicit none

    ! Common blocks
    include "GLBLCNTL.f90"


    ! Variables
    integer :: mxch,nch
    character(mxch) :: fn

    !     nch of 251 is key to save, not load, filename
    if (.not.VARIANT_SELECTED()) then
       nch = -FVS_NO_VARIANT
       return
    end if

    if (nch == 251) then
       keywordfile = fn
       return
    else
       fn = " "
    end if

    if (mxch < 1) return

    nch = min(mxch,len_trim(keywordfile))
    if (nch > 0) fn = keywordfile(:nch)
    return
  end subroutine fvsGetKeywordFileName

  subroutine fvsSetRtnCode (rtnCode)
    use FVS_API_LINKS_MOD, only: FILCLOSE
    implicit none
    ! Common blocks
    include "GLBLCNTL.f90"
    ! Variables
    integer :: rtnCode


    if (.not.VARIANT_SELECTED()) return
    fvsRtnCode = rtnCode

    !     if in an error state, close the files.

    if (fvsRtnCode /= 0) call filclose
    return
  end subroutine fvsSetRtnCode

  subroutine fvsGetRtnCode (rtnCode)
    implicit none

    ! Common blocks
    include "GLBLCNTL.f90"
    ! Variables
    integer :: rtnCode


    if (.not.VARIANT_SELECTED()) then
       rtnCode = FVS_NO_VARIANT
       return
    end if

    rtnCode = fvsRtnCode
    return
  end subroutine fvsGetRtnCode

  subroutine fvsStopPoint (LOCODE,ISTOPDONE)
    use FVS_API_LINKS_MOD, only: PUTSTD
    implicit none

    !     note that this routine is called during the simulation

    ! Common blocks
    include "PRGPRM.f90"
    include "GLBLCNTL.f90"
    include "CONTRL.f90"

    ! Variables
    integer :: LOCODE,ISTOPDONE,i,tmpyr

    if (.not.VARIANT_SELECTED()) then
       ISTOPDONE = -FVS_NO_VARIANT
       return
    end if

    ISTOPDONE = 0
    stopstatcd = 0
    !c      print *,"in fvsStopPoint,LOCODE",LOCODE
    if (LOCODE == -1) then
       restartcode = 100
       stopstatcd = 2
       ISTOPDONE = 1
       return
    end if
    if (LOCODE == 0) return

    !c      print *,"in fvsStopPoint,majorstopptyear=",majorstopptyear,
    !c     -  " majorstopptcode=",majorstopptcode," icyc=",icyc,"iy(icyc)=",
    !c     -  iy(icyc)," +1=",iy(icyc+1)

    if (majorstopptyear == 0 .or. majorstopptcode == 0) goto 100

    if (majorstopptcode > 0 .and. &
         & majorstopptcode /= LOCODE) goto 100

    if (majorstopptyear > 0 .and. &
         & (majorstopptyear < iy(icyc) .or. &
         & majorstopptyear >= iy(icyc+1))) goto 100

    if (majorstopptyear > 0) then
       tmpyr = majorstopptyear
    else
       tmpyr = iy(icyc)
    end if

    !     If the program is "stopping", then store the data (unless there is

    if (jstash /= -1) then
       if (firstWrite == 1) then
          i = len_trim(keywordfile)
          write (jstash) LOCODE,tmpyr,i,keywordfile(:i)
          call flush(jstash)
          firstWrite = 0
       end if
       call putstd
    end if

    stopstatcd = 1 ! stop was caused by stopWithStore
    restartcode = LOCODE
    ISTOPDONE = 1
    return

    100 continue
    !c      print *,"in fvsStopPoint,minorstopptyear=",minorstopptyear,
    !c     -  " minorstopptcode=",minorstopptcode," icyc=",icyc,"iy(icyc)=",
    !c     -  iy(icyc)," iy(icyc+1)=",iy(icyc+1)

    if (minorstopptcode == 0) return

    if (minorstopptcode > 0 .and. minorstopptcode /= LOCODE) return

    if (minorstopptyear > 0 .and. &
         & (minorstopptyear < iy(icyc) .or. &
         & minorstopptyear >= iy(icyc+1))) return

    stopstatcd = 3 ! stop was caused by stopWithoutStore
    restartcode = LOCODE
    ISTOPDONE = 1
    !c      print *,"in fvsStopPoint,ISTOPDONE=",ISTOPDONE
    return

    !     This entry is called from places in FVS or its routines to see if
    !     the stop point was found and "returning" is in progress.

    entry getAmStopping (ISTOPDONE)
    if (.not.VARIANT_SELECTED()) then
       ISTOPDONE = -FVS_NO_VARIANT
       return
    end if

    if (stopstatcd > 0) then
       ISTOPDONE = 1
    else
       ISTOPDONE = 0
    end if
    return
  end subroutine fvsStopPoint

end module CMDLINE_MOD
