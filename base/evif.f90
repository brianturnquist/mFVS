!===============================================!
!   Compile and store conditional expressions   !
!===============================================!
! BASE $Id$
! Checked home of EVIF (MOD11b). Internal callers import it from this module,
! so the compiler checks their arguments; base/evif.f90 keeps the legacy
! external procedure.
module EVIF_MOD
  implicit none
  private
  public :: EVIF

contains

  subroutine EVIF (KEYWRD,ARRAY,LNOTBK,IRECNT,IREAD,RECORD, &
       & KARD,JOSTND,LDEBUG,LKECHO)
    use CMDLINE_MOD, only: fvsGetRtnCode
    use EVCOMP_MOD, only: EVCOMP
    use EVTACT_MOD, only: EVEND
    use ERRGRO_MOD, only: ERRGRO
    use OPCOM_MOD, only: MAXEVT, LEVUSE, LOPEVN, ICOD, IEVT, IEVNTS
    implicit none

    !     COMPILES AND STORES THE IF EXPRESSION.

    !     EVENT MONITOR ROUTINE - NL CROOKSTON - AUG 1982 - MOSCOW, ID.

    !     ARGUMENTS:
    !     KEYWRD= THE 8-CHAR KEYWORD.
    !     ARRAY = THE ARRAY OF VALUES ON THE KEYWORD RECORD.
    !     LNOTBK= TRUE IF CORRESPONDING VALUE ON THE KEYWORD RECORD IS
    !             ENTERED, FALSE IF LEFT BLANK.
    !     IRECNT= THE KEYWORD FILE RECORD COUNT.
    !     RECORD= CHAR RECORD STRING.
    !     KARD  = C*10 BY 7 KEYWORD FIELDS.
    !     IREAD = THE KEYWORD FILE DATA SET REFERENCE NUMBER.
    !     JOSTND= PRINT DATA SET REFERENCE NUMBER.
    !     LDEBUG= TRUE IF DEBUGGING.

    ! Common blocks
    include 'PRGPRM.f90'

    ! Variables
    integer :: JOSTND,IREAD,IRECNT,IWAIT,IRC,IRTNCD
    real    :: ARRAY(12)
    logical :: LNOTBK(12),LDEBUG,LKECHO
    character(len=8) :: KEYWRD
    character(len=*) :: RECORD
    character(len=10) :: KARD(12)

    !     IF THIS IF FOLLOWS ANOTHER IF WITHOUT AN INTERMEDIATE ENDIF,
    !     THEN: CALL EVEND TO CLOSE THE PREVIOUS EVENT.

    if (LOPEVN) call EVEND (LDEBUG,JOSTND,IRECNT,KEYWRD,ARRAY, &
         & LNOTBK,KARD,-1,LKECHO)

    !     ENTRY EVEND IN SUBROUTINE EVTACT INCREMENTS IEVT.  CHECK ON
    !     THE MAGNITUDE OF IEVT TO INSURE IT IS NOT OVER MAXEVT.  IF
    !     IT IS, ISSUE AN ERROR AND ABEND THE RUN.

    if (IEVT.gt.MAXEVT) call ERRGRO(.false.,10)
    call fvsGetRtnCode(IRTNCD)
    if (IRTNCD.ne.0) return

    !     WRITE THE KEYWORD AND FIRST PARM.

    IWAIT = 1
    if (LNOTBK(1)) IWAIT = IFIX(ARRAY(1))
    if (LKECHO)write(JOSTND,5) KEYWRD,IWAIT
    5 format (/A8,'   MINIMUM DELAY TIME BETWEEN RESPONSES', &
         & ' TO THE EVENT = ',I5)

    !     SET UP THE POINTERS IN THE EVENT ARRAY.

    IEVNTS(IEVT,1) = ICOD
    IEVNTS(IEVT,2) = -1
    IEVNTS(IEVT,3) = IWAIT
    LEVUSE = .true.

    !     READ AND COMPILE THE IF-EXPRESSION.

    call EVCOMP (IRC,IREAD,JOSTND,RECORD,LDEBUG,IRECNT,LKECHO)
    call fvsGetRtnCode(IRTNCD)
    if (IRTNCD.ne.0) return

    !     SET LOPEVN=TRUE TO INDECATE THAT THE EVENT HAS BEEN ENTERED.

    LOPEVN = .true.
    return
  end subroutine EVIF

end module EVIF_MOD
