PROGRAM MAIN
  USE FVS_CONTROL_MOD, only: FVSSETCMDLINE
  USE FVSVERSION
  use ERRGRO_MOD, only: fvsGetICCode
  use FVS_MOD, only: FVS
  use VARIANT_SELECTION_MOD, only: SELECT_COMMAND_LINE_VARIANT
  use COMPONENT_CONFIG_MOD, only: FVS_COMPONENT_CONFIG_ERROR
  use SPECIES_CROSSWALK_REPORT_MOD, only: CROSSWALK_OPTION, REPORT_SPECIES_CROSSWALK
  use, intrinsic :: iso_fortran_env, only: error_unit
  IMPLICIT NONE

  INTEGER rtnCode, lenCL, i, arglen, argstat, nargs
  CHARACTER(LEN=32)                   :: arg
  CHARACTER(LEN=FVS_VERSION_BUFLEN)   :: vbuf
  CHARACTER(LEN=FVS_BUILDINFO_BUFLEN) :: ibuf
  INTEGER(KIND=C_INT)                 :: nch
  LOGICAL :: wantHelp, wantVersion, wantBuildInfo

  ! Check for the help and version flags before anything else, in any position, so that
  ! "FVS --variant=ie --version" reports the version instead of starting a run. They exit
  ! without initializing the simulation - no keyfile or tree data required.
  nargs = COMMAND_ARGUMENT_COUNT()
  wantHelp = .false.
  wantVersion = .false.
  wantBuildInfo = .false.
  DO i = 1, nargs
    CALL GET_COMMAND_ARGUMENT(i, arg, arglen, argstat)
    IF (TRIM(arg) .EQ. '--help' .OR. TRIM(arg) .EQ. '-h') wantHelp = .true.
    IF (TRIM(arg) .EQ. '--version') wantVersion = .true.
    IF (TRIM(arg) .EQ. '--build-info') wantBuildInfo = .true.
  END DO
  IF (wantHelp) THEN
    CALL PRINT_USAGE()
    STOP
  ELSE IF (wantVersion) THEN
    CALL fvsGetVersion(vbuf, FVS_VERSION_BUFLEN, nch)
    WRITE(*,'(A)') vbuf(1:nch)
    STOP
  ELSE IF (wantBuildInfo) THEN
    CALL fvsGetBuildInfo(ibuf, FVS_BUILDINFO_BUFLEN, nch)
    WRITE(*,'(A)') ibuf(1:nch)
    STOP
  END IF

  ! The species crosswalk report is an action of its own; its --surrogate options follow it.
  IF (nargs .GT. 0) THEN
    CALL GET_COMMAND_ARGUMENT(1, arg, arglen, argstat)
    IF (arg .EQ. CROSSWALK_OPTION .OR. INDEX(arg,CROSSWALK_OPTION//'=') .EQ. 1) THEN
      CALL REPORT_SPECIES_CROSSWALK(rtnCode)
      IF (rtnCode .NE. 0) STOP 1
      STOP
    END IF
  END IF

  CALL SELECT_COMMAND_LINE_VARIANT(rtnCode)
  IF (rtnCode .NE. 0) THEN
    WRITE(error_unit,'(A)') 'FVS requires one valid --variant=xx selection.'
    WRITE(error_unit,'(A)') 'Run FVS --help for the options.'
    STOP 1
  END IF

  lenCL = 0
  CALL fvsSetCmdLine(' ', lenCL, rtnCode)
  IF (rtnCode .EQ. FVS_COMPONENT_CONFIG_ERROR) STOP 1
  IF (rtnCode .NE. 0) GOTO 10

  DO
    CALL FVS(rtnCode)
    IF (rtnCode .NE. 0) EXIT
  ENDDO

10 CONTINUE

  CALL fvsGetICCode(i)

  IF (i .EQ. 0) STOP

  GO TO (11,12,13,14,15), i
11 CONTINUE
  STOP 10
12 CONTINUE
  STOP 20
13 CONTINUE
  STOP 30
14 CONTINUE
  STOP 40
15 CONTINUE
  STOP 50

CONTAINS

  SUBROUTINE PRINT_USAGE()
    WRITE(*,'(A)') 'Usage: FVS --variant=XX --keywordfile=FILE [--stoppoint=CODE,YEAR[,FILE]] [--component-config=FILE]'
    WRITE(*,'(A)') '       FVS --variant=XX --restart=FILE [--stoppoint=CODE,YEAR[,FILE]]'
    WRITE(*,'(A)') '       FVS --species-crosswalk=BASE,DONOR [--surrogate=INDEX:DONOR ...]'
    WRITE(*,'(A)') '       FVS --version | --build-info | --help'
    WRITE(*,'(A)') ''
    WRITE(*,'(A)') '  --variant=XX            two-letter variant code, any case (required for a run):'
    WRITE(*,'(A)') '                          ak bc bm ca ci cr cs ec em ie kt ls nc ne oc on op pn sn so tt ut wc ws'
    WRITE(*,'(A)') '  --keywordfile=FILE      keyword file to run; without it FVS asks for one on standard input'
    WRITE(*,'(A)') '  --stoppoint=CODE,YEAR[,FILE]  stop at a stop point and write the stop file FILE'
    WRITE(*,'(A)') '  --restart=FILE          resume a stop file written by this program and variant'
    WRITE(*,'(A)') '  --component-config=FILE take equation donors from FILE and print the component report'
    WRITE(*,'(A)') '  --species-crosswalk=BASE,DONOR  print the species mapping from BASE to DONOR and exit;'
    WRITE(*,'(A)') '                          must be the first argument'
    WRITE(*,'(A)') '  --version               print the version and exit'
    WRITE(*,'(A)') '  --build-info            print the build details and exit'
    WRITE(*,'(A)') '  --help, -h              print this message and exit'
    WRITE(*,'(A)') ''
    WRITE(*,'(A)') 'Options take the form --name=value. Other arguments are ignored.'
  END SUBROUTINE PRINT_USAGE

END
