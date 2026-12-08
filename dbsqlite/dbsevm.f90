!=======================!
!   dbsqlite : dbsevm   !
!=======================!
! DBSQLITE $Id$
! Checked home of DBSEVM (MOD11d). Internal callers import it from this
! module, so the compiler checks their arguments; dbsqlite/dbsevm.f90 keeps
! the legacy external procedure.
module DBSEVM_MOD
  implicit none
  private
  public :: DBSEVM

contains

  subroutine DBSEVM (ITODO,IACTK,IDT,JOSTND)
    use DBSEXECSQL_MOD, only: DBSEXECSQL
    use DBSOPEN_MOD, only: DBSOPEN
    use OPFIND_MOD, only: OPGETC, OPDONE
    use DB_STATE_MOD, only: IOUTDBREF, IINDBREF, DSNOUT, DSNIN
    implicit none

    !     PURPOSE: TO RUN SCHEDULED DBS COMMANDS

    ! Common blocks

    ! Variables
    character(len=2000) :: SQLCMD
    integer :: ITODO,IACTK,IDT,IRC,KODE,JOSTND
    call OPGETC (ITODO,SQLCMD)

    if (SQLCMD.eq.' ') return

    !     PREPROCESS THE COMMAND STRING.

    IRC = 1
    KODE = 0
    if (IACTK.eq.101) then ! 101 IS SQLIN
       !SPECIFY TRUE FOR SCHEDULED
       if (IinDBref.eq.-1) call DBSOPEN(.false.,.true.,KODE)
       !       CHECK TO SEE IF CONNECTION WAS SUCCESSFUL
       if (KODE.eq.1) then
          write (JOSTND,100)TRIM(DSNIN)
          100 format(T12,'DBS ERROR: INPUT CONNECTION FAILED FOR DSN: ',A)
          return
       end if
       call DBSEXECSQL(SQLCMD,IinDBref,.true.,IRC)
    else if (IACTK.eq.102) then ! 102 IS SQLOUT
       !SPECIFY TRUE FOR SCHEDULED
       if (IoutDBref.eq.-1) call DBSOPEN(.false.,.true.,KODE)
       !       CHECK TO SEE IF CONNECTION WAS SUCCESSFUL
       if (KODE.eq.1) then
          write (JOSTND,200)TRIM(DSNOUT)
          200 format(T12,'DBS ERROR: OUTPUT CONNECTION FAILED FOR DSN: ',A)
          return
       end if
       call DBSEXECSQL(SQLCMD,IoutDBref,.true.,IRC)
    end if
    if (IRC.eq.0) call OPDONE (ITODO,IDT)
    return
  end subroutine DBSEVM

end module DBSEVM_MOD
