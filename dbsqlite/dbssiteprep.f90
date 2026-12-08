!============================!
!   dbsqlite : dbssiteprep   !
!============================!
! DBSQLITE $Id: dbsstats.f 2620 2019-03-08 18:22:51Z nickcrookston $
! Checked home of DBSSITEPREP (MOD11g). Internal callers import it from this
! module, so the compiler checks their arguments; dbsqlite/dbssiteprep.f90
! keeps the legacy external procedure.
module DBSSITEPREP_MOD
  use DB_TEXT_MOD, only: SQL_TEXT
  implicit none
  private
  public :: DBSSITEPREP

contains

  subroutine DBSSITEPREP(NOYEAR,MECHYEAR,BURNYEAR,PCTNONE,&
       &PCTMECH,PCTBURN)
    use DBSCASE_MOD, only: DBSCASE
    use DB_STATE_MOD, only: IOUTDBREF, IREG2, CASEID
    use PLOT_MOD, only: NPLT
    implicit none

    !     PURPOSE: TO POPULATE A DATABASE WITH THE PROGNOSIS MODEL
    !              SITE PREP SUMMARY OUTPUT
    !     AUTH: M. SHETTLES -- FMSC -- AUGUST 2019

    ! Common blocks
    include 'PRGPRM.f90'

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
    integer :: ColNumber,iret,NOYEAR,MECHYEAR,BURNYEAR
    integer :: PCTNONE,PCTMECH,PCTBURN
    character(len=2000) :: SQLStmtStr

    !OMMONS END

    integer :: fsql3_tableexists,fsql3_exec,fsql3_bind_int,fsql3_step,fsql3_prepare,fsql3_finalize

    if (IREG2.ne.1) return

    call DBSCASE(1)
    !     DEFINE TAABLENAME

    iRet = fsql3_tableexists(IoutDBref,'FVS_Regen_SitePrep'//CHAR(0))

    !       SITE PREP SUMMARY

    if (iRet.eq.0) then
       SQLStmtStr = 'CREATE TABLE FVS_Regen_SitePrep('//&
            &'CaseID text not null,'//&
            &'StandID text not null,'//&
            &'YearNone int null,'//&
            &'YearMech int null,'//&
            &'YearBurn int null,'//&
            &'PcntNone int null,'//&
            &'PcntMech int null,'//&
            &'PcntBurn int null);'//CHAR(0)

       iRet = fsql3_exec(IoutDBref,SQLStmtStr)
       if (iRet .ne.0) then
          IREG2 = 0
          return
       end if
    end if

    write(SQLStmtStr,*)'INSERT INTO FVS_Regen_SitePrep',&
         &' (CaseID,StandID,YearNone,YearMech,YearBurn,',&
         &'PcntNone,PcntMech,PcntBurn)',&
         &'VALUES(''',CASEID,''',''',SQL_TEXT(NPLT),''',?,?,?,?,?,?);'

    iRet = fsql3_prepare(IoutDBref,trim(SQLStmtStr)//CHAR(0))
    if (iRet .ne.0) then
       IREG2 = 0
       return
    end if

    ColNumber = 1
    iRet = fsql3_bind_int(IoutDBref,ColNumber,NOYEAR)
    ColNumber = ColNumber+1
    iRet = fsql3_bind_int(IoutDBref,ColNumber,MECHYEAR)
    ColNumber = ColNumber+1
    iRet = fsql3_bind_int(IoutDBref,ColNumber,BURNYEAR)
    ColNumber = ColNumber+1
    iRet = fsql3_bind_int(IoutDBref,ColNumber,PCTNONE)
    ColNumber = ColNumber+1
    iRet = fsql3_bind_int(IoutDBref,ColNumber,PCTMECH)
    ColNumber = ColNumber+1
    iRet = fsql3_bind_int(IoutDBref,ColNumber,PCTBURN)
    iRet = fsql3_step(IoutDBref)
    iRet = fsql3_finalize(IoutDBref)
    if (iRet.ne.0) then
       IREG2 = 0
    end if
    return
  end subroutine DBSSITEPREP

end module DBSSITEPREP_MOD
