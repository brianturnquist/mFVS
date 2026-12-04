!=========================!
!   dbsqlite : dbsclose   !
!=========================!
! DBSQLITE $Id$
! Checked home of DBSCLOSE (MOD11d). Internal callers import it from this
! module, so the compiler checks their arguments; dbsqlite/dbsclose.f90 keeps
! the legacy external procedure.
module DBSCLOSE_MOD
  implicit none
  private
  public :: DBSCLOSE

contains

  subroutine DBSCLOSE(LCOUT,LCIN)
    use DB_STATE_MOD, only: IOUTDBREF, IINDBREF, IMEMDB
    implicit none

    !     PURPOSE: TO CLOSE DATABASE CONNECTIONS

    ! Common blocks

    !DEC$ ATTRIBUTES DLLIMPORT :: FSQL3_ADDCOLIFABSENT
    !DEC$ ATTRIBUTES DLLIMPORT :: FSQL3_BIND_DOUBLE
    !DEC$ ATTRIBUTES DLLIMPORT :: FSQL3_BIND_INT
    !DEC$ ATTRIBUTES DLLIMPORT :: FSQL3_BIND_TEXT
    !DEC$ ATTRIBUTES DLLIMPORT :: FSQL3_CLOSE
    !DEC$ ATTRIBUTES DLLIMPORT :: FSQL3_COLCNT
    !DEC$ ATTRIBUTES DLLIMPORT :: FSQL3_COLDOUBLE
    !DEC$ ATTRIBUTES DLLIMPORT :: FSQL3_COLINT
    !DEC$ ATTRIBUTES DLLIMPORT :: FSQL3_COLISNULL
    !DEC$ ATTRIBUTES DLLIMPORT :: FSQL3_COLNAME
    !DEC$ ATTRIBUTES DLLIMPORT :: FSQL3_COLREAL
    !DEC$ ATTRIBUTES DLLIMPORT :: FSQL3_COLTEXT
    !DEC$ ATTRIBUTES DLLIMPORT :: FSQL3_COLTYPE
    !DEC$ ATTRIBUTES DLLIMPORT :: FSQL3_ERRMSG
    !DEC$ ATTRIBUTES DLLIMPORT :: FSQL3_EXEC
    !DEC$ ATTRIBUTES DLLIMPORT :: FSQL3_FINALIZE
    !DEC$ ATTRIBUTES DLLIMPORT :: FSQL3_OPEN
    !DEC$ ATTRIBUTES DLLIMPORT :: FSQL3_PREPARE
    !DEC$ ATTRIBUTES DLLIMPORT :: FSQL3_RESET
    !DEC$ ATTRIBUTES DLLIMPORT :: FSQL3_STEP
    !DEC$ ATTRIBUTES DLLIMPORT :: FSQL3_TABLEEXISTS
#if !(_WIN64)
    !DEC$ ATTRIBUTES ALIAS:'_FSQL3_ADDCOLIFABSENT' :: FSQL3_ADDCOLIFABSENT
    !DEC$ ATTRIBUTES ALIAS:'_FSQL3_BIND_DOUBLE'    :: FSQL3_BIND_DOUBLE
    !DEC$ ATTRIBUTES ALIAS:'_FSQL3_BIND_INT'       :: FSQL3_BIND_INT
    !DEC$ ATTRIBUTES ALIAS:'_FSQL3_BIND_TEXT'      :: FSQL3_BIND_TEXT
    !DEC$ ATTRIBUTES ALIAS:'_FSQL3_CLOSE'          :: FSQL3_CLOSE
    !DEC$ ATTRIBUTES ALIAS:'_FSQL3_COLCNT'         :: FSQL3_COLCNT
    !DEC$ ATTRIBUTES ALIAS:'_FSQL3_COLDOUBLE'      :: FSQL3_COLDOUBLE
    !DEC$ ATTRIBUTES ALIAS:'_FSQL3_COLINT'         :: FSQL3_COLINT
    !DEC$ ATTRIBUTES ALIAS:'_FSQL3_COLISNULL'      :: FSQL3_COLISNULL
    !DEC$ ATTRIBUTES ALIAS:'_FSQL3_COLNAME'        :: FSQL3_COLNAME
    !DEC$ ATTRIBUTES ALIAS:'_FSQL3_COLREAL'        :: FSQL3_COLREAL
    !DEC$ ATTRIBUTES ALIAS:'_FSQL3_COLTEXT'        :: FSQL3_COLTEXT
    !DEC$ ATTRIBUTES ALIAS:'_FSQL3_COLTYPE'        :: FSQL3_COLTYPE
    !DEC$ ATTRIBUTES ALIAS:'_FSQL3_ERRMSG'         :: FSQL3_ERRMSG
    !DEC$ ATTRIBUTES ALIAS:'_FSQL3_EXEC'           :: FSQL3_EXEC
    !DEC$ ATTRIBUTES ALIAS:'_FSQL3_FINALIZE'       :: FSQL3_FINALIZE
    !DEC$ ATTRIBUTES ALIAS:'_FSQL3_OPEN'           :: FSQL3_OPEN
    !DEC$ ATTRIBUTES ALIAS:'_FSQL3_PREPARE'        :: FSQL3_PREPARE
    !DEC$ ATTRIBUTES ALIAS:'_FSQL3_RESET'          :: FSQL3_RESET
    !DEC$ ATTRIBUTES ALIAS:'_FSQL3_STEP'           :: FSQL3_STEP
    !DEC$ ATTRIBUTES ALIAS:'_FSQL3_TABLEEXISTS'    :: FSQL3_TABLEEXISTS
#endif

    ! Variables
    integer,parameter :: MxMsg = 100
    character(LEN = MxMsg) :: Msg
    integer :: fsql3_close,fsql3_errmsg,fsql3_finalize,I
    logical :: LCOUT,LCIN

    !     IN MEMORY MODE THE OUTPUT DATABASE STAYS OPEN UNTIL
    !     fvsSetMemoryTables TURNS MEMORY MODE OFF.
    if (IoutDBref.ge.0.and. LCOUT .and. IMEMDB.eq.0) then
       I = fsql3_finalize(IoutDBref)
       if (I.ne.0) then
          I = fsql3_errmsg(IoutDBref,Msg,MxMsg)
          print *," IoutDBref=",IoutDBref,&
               &"DBS finalize error msg for DSNOUT=",Msg(:I)
       end if
       I = fsql3_close(IoutDBref)
       IoutDBref = -1
    end if

    if (IinDBref.ge.0.and. LCIN) then
       I = fsql3_finalize(IinDBref)
       if (I.ne.0) then
          I = fsql3_errmsg(IinDBref,Msg,MxMsg)
          print *," IoutDBref=",IinDBref,&
               &"DBS finalize error msg for DSNIN=",Msg(:I)
       end if
       I = fsql3_close(IinDBref)
       IinDBref = -1
    end if
  end subroutine DBSCLOSE

end module DBSCLOSE_MOD
