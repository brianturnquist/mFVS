!====================================!
!   Compile user defined variables   !
!====================================!
! BASE $Id$
! Checked home of EVUSRV (MOD11b). Internal callers import it from this
! module, so the compiler checks their arguments; base/evusrv.f90 keeps the
! legacy external procedure.
module EVUSRV_MOD
  implicit none
  private
  public :: EVUSRV

contains

  subroutine EVUSRV (RECORD,KEYWRD,ARRAY,LNOTBK,IREAD,JOSTND, &
       & LDEBUG,IRECNT)
    use CMDLINE_MOD, only: fvsGetRtnCode
    use EVMKV_MOD, only: EVMKV
    use ALGCMP_MOD, only: ALGCMP
    use ALGEXP_MOD, only: ALGEXP
    use ALGKEY_MOD, only: ALGKEY
    use ERRGRO_MOD, only: ERRGRO
    use OPNEW_MOD, only: OPNEW
    use OPCOM_MOD, only: MAXCOD, MAXPRM, MXEXPR, MXPTDO, MXTST5, CEXPRS, ICOD, IMPL, ITOPRM, &
         &IEVCOD, IPTODO, PARMS
    implicit none

    !     CALLED FROM INITRE.  READS, COMPILES, AND STORES USER
    !     DEFINED VARIABLES.  CALLS ALGCMP TO COMPILE THEM.

    !     EVENT MONITOR ROUTINE - N.L. CROOKSTON  - APRIL 1987
    !     FORESTRY SCIENCES LABORATORY - MOSCOW, ID 83843

    !     RECORD= CHARACTER STRING.
    !     ARRAY = ARRAY OF PARAMETERS
    !     LNOTBK= TRUE IF CORRESPONDING PARM FIELD IS NOT BLANK.
    !     IREAD = READER DATA SET REFERENCE NUMBER.
    !     JOSTND= OUTPUT DATA SET REFERENCE NUMBER.
    !     LDEBUG= DEBUG OUTPUT IS REQUESTED.
    !     IRECNT= RECORD COUNTER.

    ! Common blocks
    include 'PRGPRM.f90'

    ! Variables
    integer :: IRECNT,JOSTND,IREAD,IDT,IRC,LCLFT,LENCEX,IRCKEY,IKEY
    integer :: IRTNCD
    real    :: ARRAY(12)
    logical :: LDEBUG,LNOTBK(12)
    character(len=20) :: CLEFT
    character(len=*) :: RECORD
    character(len=8) :: KEYWRD

    !     SET UP THE DEFAULT DATE FOR SCHEDULING THE COMPUTATIONS AND
    !     WRITE THE MESSAGE:

    IDT = 1
    if (LNOTBK(1)) IDT = IFIX(ARRAY(1))
    write (JOSTND,4031) KEYWRD,IDT
    4031 format (/A8,'   DATE/CYCLE=',I5,'; DEFINE THE FOLLOWING:'/)

    !     READ THE EXPRESSION AND PLACE IT INTO THE CEXPRS ARRAY.

    10 continue
    call ALGEXP (CEXPRS,LENCEX,MXEXPR,CLEFT,LCLFT,RECORD,IRECNT, &
         & IREAD,JOSTND,IRC)
    call fvsGetRtnCode(IRTNCD)
    if (IRTNCD.ne.0) return

    !     RETURN CODES, IRC: 0=OK,1='END  ' WAS FOUND. OTHER ERRORS ARE
    !     HANDLED INTERNALLY.

    if (IRC.eq.1) goto 30

    !     FIND OUT IF THE LEFT HAND TOKEN (USER DEFINED VARIABLE) IS A
    !     RESERVED KEYWORD (AN EVENT MONITOR VARIABLE OR A LEVEL
    !     USER DEFINED VARIABLE).

    call ALGKEY (CLEFT,LCLFT,IKEY,IRCKEY)
    if (IRCKEY.ne.0) then
       call EVMKV(CLEFT)
       call ALGKEY (CLEFT,LCLFT,IKEY,IRCKEY)
    end if

    !     IF IRCKEY IS ZERO AND IF IKEY IS LESS THAN 500 OR OVER 599, IT IS
    !     RESERVED...ISSUE AN ERROR MESSAGE AND BRANCH TO PROCESS ANOTHER.

    if (IRCKEY.eq.0) then
       if (IKEY.lt.500 .or. IKEY.gt.500+MXTST5) then
          call ERRGRO (.true.,15)
          goto 10
       end if
    end if

    !     IF IRCKEY IS NOT ZERO, THEN THE VARIABLE NAME CAN NOT BE
    !     DEFINED. ISSUE ERROR MSG AND BRANCH TO PROCESS NEXT EXPRESSION.

    if (IRCKEY.eq.1) then
       call ERRGRO (.true.,10)
       call ERRGRO (.true.,12)
       write (JOSTND,*) 'ISSUED IN EVUSRV CANNOT DEFINE VARIABLE'
       goto 10
    end if

    !     CALL ALGCMP TO COMPILE THE EXPRESSION.  SAVE THE STARTING
    !     LOCATION OF THE OPCODE IN ARRAY(4)...(THIRD PARMS FOR THE OP).

    ARRAY(4) = FLOAT(ICOD)
    call ALGCMP (IRC,.false.,CEXPRS,LENCEX,JOSTND,LDEBUG,1000, &
         & IPTODO,MXPTDO,IEVCOD,ICOD,MAXCOD,PARMS,IMPL,ITOPRM,MAXPRM)

    !     IF WE GET A NON-ZERO RETURN CODE, ISSUE A GENERAL PURPOSE
    !     ERROR MESSAGE AND BRANCH TO PROCESS THE NEXT EXPRESSION.

    if (IRC.gt.0) then
       call ERRGRO (.true.,12)
       goto 10
    end if

    !     CALL OPNEW TO ADD THE OPTION TO THE ACTIVITY SCHEDULE...
    !     (THE FIRST PARAMETER WILL BE 0.0).

    ARRAY(2) = 0.0
    ARRAY(3) = FLOAT(IKEY)
    call OPNEW (IRC,IDT,33,3,ARRAY(2))

    !     IF THE RETURN CODE IS GT 0, A WARNING MSG WAS ISSUED VIA ERRGRO.

    if (IRC.gt.0) goto 10

    !     PROCESS THE NEXT EXPRESSION.

    goto 10
    30 continue
    return
  end subroutine EVUSRV

end module EVUSRV_MOD
