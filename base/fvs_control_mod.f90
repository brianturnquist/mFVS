!================================================!
!   Command-line setup and restart operations    !
!================================================!
! BASE $Id$
module FVS_CONTROL_MOD
  use VARCFG_MOD, only: VARIANT_SELECTED, NORMALIZE_VARIANT, CFG_VARIANTCD, &
       &FVS_NO_VARIANT, FVS_VARIANT_CONFLICT
  use COMPONENT_CONFIG_MOD, only: IS_COMPONENT_CONFIG_OPTION, SET_COMPONENT_CONFIG_PATH, &
       &COMPONENT_CONFIG, READ_COMPONENT_CONFIG, REPORT_COMPONENT_CONFIG, FVS_COMPONENT_CONFIG_ERROR, &
       &HAS_COMPONENT_OVERRIDE, INSTALL_COMPONENT_OVERRIDES
  use CMDLINE_MOD, only: fvsGetRtnCode, fvsSetRtnCode
  implicit none
  private

  ! A stop file starts with this name, the format number and the variant.
  ! Change the number whenever the stored fields change (PUTSTD, CHPUT and the
  ! routines they call).
  character(len=8), parameter :: STOP_FILE = 'mFVSstop'
  integer, parameter :: STOP_FORMAT = 2

  public :: fvsSetCmdLine, fvsRestart, fvsRestartLastStand
  public :: fvsStopPoint, getAmStopping

contains

  subroutine fvsSetCmdLine(theCmdLine,lenCL,IRTNCD)
    use, intrinsic :: iso_fortran_env, only: error_unit
    use FILCLOSE_MOD, only: FILCLOSE
    use GENRPT_MOD, only: GENRPT
    use FILOPN_MOD, only: FILOPN
    use GLBLCNTL_MOD, only: KEYWORDFILE, RESTARTFILE, STOPPTFILE, FIRSTWRITE, FVSRTNCODE, &
         &JDSTASH, JSTASH, MAJORSTOPPTCODE, MAJORSTOPPTYEAR, MAXSTOPPTS, MINORSTOPPTCODE, &
         &MINORSTOPPTYEAR, ORIGINALRESTARTCODE, OLDSTOPYR, READFILEPOS, RESTARTCODE, STOPSTATCD
    implicit none

    ! Common blocks


    ! Variables
    integer :: i,n,irtn,ieq,iend,lenCL,IRTNCD,CMDLEN
    logical :: fstat,LEGACY_ARGS,CHECKPOINT_REQUESTED
    character(len=256) :: arg
    character(len=lenCL) :: theCmdLine
    character(len=1024) :: cmdLcopy
    character(len=8) :: fileid
    character(len=2) :: filevar
    character(len=:), allocatable :: CONFIG_PATH,OPTION
    type(COMPONENT_CONFIG) :: CONFIG

    if (.not.VARIANT_SELECTED()) then
       IRTNCD = FVS_NO_VARIANT
       return
    end if

    if (lenCL > 0) then
       cmdLcopy = theCmdLine(:lenCL)
    else
       cmdLcopy = " "
       LEGACY_ARGS = .true.
       n = command_argument_count()
       i = 0
       do
          i = i+1
          if (i > n) exit
          call get_command_argument(i,arg,iend,irtn)
          if (IS_COMPONENT_CONFIG_OPTION(arg)) then
             ! Keep the native argument boundary for config paths with spaces.
             allocate(character(len=iend) :: OPTION)
             call get_command_argument(i,OPTION,status=irtn)
             if (irtn /= 0) then
                IRTNCD = FVS_COMPONENT_CONFIG_ERROR
                return
             end if
             call SET_COMPONENT_CONFIG_PATH(OPTION,CONFIG_PATH,irtn)
             if (irtn /= 0) then
                IRTNCD = irtn
                return
             end if
             deallocate(OPTION)
          else if (irtn /= 0) then
             ! Preserve the old argument limit for the legacy options.
             LEGACY_ARGS = .false.
          else if (LEGACY_ARGS) then
             if (i == 1) then
                cmdLcopy = arg(:iend) // " "
             else
                cmdLcopy = trim(cmdLcopy)// " " // arg(:iend)
             end if
          end if
       end do
       lenCL = len_trim(cmdLcopy)
    end if


    ! Validate the run options before clearing command state or opening a
    ! keyword, stop or restart file. Emit a report only on explicit request.
    call CHECK_RUN_OPTIONS(cmdLcopy,CONFIG_PATH,CHECKPOINT_REQUESTED,irtn)
    if (irtn == 0 .and. allocated(CONFIG_PATH)) call READ_COMPONENT_CONFIG(CONFIG_PATH,CONFIG,irtn)
    if (irtn /= 0) then
       IRTNCD = irtn
       return
    end if
    ! Existing checkpoint files have no component identity or species map.
    ! Reject the combination before opening any run file or replacing state.
    if (HAS_COMPONENT_OVERRIDE(CONFIG) .and. CHECKPOINT_REQUESTED) then
       write(error_unit,'(A)') 'FVS component donors require run setup without --stoppoint or --restart.'
       IRTNCD = FVS_COMPONENT_CONFIG_ERROR
       return
    end if
    if (allocated(CONFIG_PATH)) call REPORT_COMPONENT_CONFIG(CONFIG)
    CMDLEN = lenCL
    ! The library scanner blanks the config token in its command copy.
    ! Stop the legacy parser at the last remaining option without changing lenCL.
    if (allocated(CONFIG_PATH)) CMDLEN = len_trim(cmdLcopy)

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

    if (CMDLEN == 0) goto 100

    i = 1
    do
       if (i >= CMDLEN) exit
       i = index(cmdLcopy(i:),"--")+i-1
       if (i == 0) exit
       ieq = index(cmdLcopy(i:),"=")
       if (ieq == 0) exit
       ieq = ieq+i-1
       iend = index(cmdLcopy(ieq+1:)," ")
       if (iend == 0) then
          iend = CMDLEN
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
       IRTNCD = fvsRtnCode
       return
       40 continue
       read (jdstash,iostat = irtn) fileid,n,filevar
       if (irtn /= 0 .or. fileid /= STOP_FILE .or. n /= STOP_FORMAT) then
          print *,"Cannot restart: this version of FVS did not write ",trim(restartfile), &
               & ". Run the simulation again to its stop point."
          fvsRtnCode = 1
          IRTNCD = fvsRtnCode
          return
       end if
       if (filevar /= CFG_VARIANTCD) then
          print *,"Cannot restart: variant ",filevar," wrote ",trim(restartfile), &
               & ", not variant ",CFG_VARIANTCD,"."
          fvsRtnCode = 1
          IRTNCD = fvsRtnCode
          return
       end if
       read (jdstash,end = 42) restartcode,oldstopyr,i,keywordfile(:i)
       goto 43
       42 continue
       print *,"Premature end of data on file=",trim(restartfile)
       fvsRtnCode = 1
       IRTNCD = fvsRtnCode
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

    call INSTALL_COMPONENT_OVERRIDES(CONFIG)
    return
  end subroutine fvsSetCmdLine

  subroutine CHECK_RUN_OPTIONS(COMMAND,CONFIG_PATH,CHECKPOINT_REQUESTED,STATUS)
    character(len=*), intent(inout) :: COMMAND
    character(len=:), allocatable, intent(inout) :: CONFIG_PATH
    logical, intent(out) :: CHECKPOINT_REQUESTED
    integer, intent(out) :: STATUS
    integer :: FIRST,LAST,START,WIDTH
    character(len=*), parameter :: WHITE = ' '//achar(9)

    STATUS = 0
    CHECKPOINT_REQUESTED = .false.
    START = 1
    do while (START <= len_trim(COMMAND))
       FIRST = verify(COMMAND(START:),WHITE)
       if (FIRST == 0) exit
       START = START+FIRST-1
       WIDTH = scan(COMMAND(START:),WHITE)-1
       if (WIDTH < 0) WIDTH = len_trim(COMMAND)-START+1
       LAST = START+WIDTH-1
       if (COMMAND(START:LAST) == '--variant') then
          STATUS = FVS_VARIANT_CONFLICT
          return
       else if (index(COMMAND(START:LAST),'--variant=') == 1) then
          if (NORMALIZE_VARIANT(COMMAND(START+10:LAST)) /= CFG_VARIANTCD) then
             STATUS = FVS_VARIANT_CONFLICT
             return
          end if
       else if (IS_COMPONENT_CONFIG_OPTION(COMMAND(START:LAST))) then
          call SET_COMPONENT_CONFIG_PATH(COMMAND(START:LAST),CONFIG_PATH,STATUS)
          if (STATUS /= 0) return
          ! Leave only legacy options for the existing command parser.
          COMMAND(START:LAST) = ' '
       else if (index(COMMAND(START:LAST),'--stoppoint=') == 1 .or. &
            &index(COMMAND(START:LAST),'--restart=') == 1) then
          CHECKPOINT_REQUESTED = .true.
       end if
       START = LAST+1
    end do
  end subroutine CHECK_RUN_OPTIONS

  subroutine fvsRestart (restrtcd)
    use GETSTD_MOD, only: GETSTD
    use GLBLCNTL_MOD, only: FVSRTNCODE, JDSTASH, ORIGINALRESTARTCODE, READFILEPOS, RESTARTCODE, &
         &SEEKREADPOS, STOPSTATCD
    implicit none

    ! Common blocks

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
    use GETSTD_MOD, only: GETSTD
    use GLBLCNTL_MOD, only: FVSRTNCODE, READFILEPOS, RESTARTCODE, SEEKREADPOS, STOPSTATCD
    implicit none

    ! Common blocks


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

  subroutine fvsStopPoint (LOCODE,ISTOPDONE)
    use PUTSTD_MOD, only: PUTSTD
    use GLBLCNTL_MOD, only: KEYWORDFILE, FIRSTWRITE, JSTASH, MAJORSTOPPTCODE, MAJORSTOPPTYEAR, &
         &MINORSTOPPTCODE, MINORSTOPPTYEAR, RESTARTCODE, STOPSTATCD
    use CONTRL_MOD, only: ICYC, IY
    implicit none

    !     note that this routine is called during the simulation

    ! Common blocks
    include "PRGPRM.f90"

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
          write (jstash) STOP_FILE,STOP_FORMAT,CFG_VARIANTCD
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

end module FVS_CONTROL_MOD
