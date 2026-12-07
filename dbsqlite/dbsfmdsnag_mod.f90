!===========================!
!   dbsqlite : dbsfmdsnag   !
!===========================!
! DBSQLITE $Id$
! Checked home of DBSFMDSNAG (MOD11e). Internal callers import it from this
! module, so the compiler checks their arguments; dbsqlite/dbsfmdsnag.f90
! keeps the legacy external procedure.
module DBSFMDSNAG_MOD
  use DB_TEXT_MOD, only: SQL_TEXT
  use VARCFG_MOD, only: CFG_LMETRICVAR
  implicit none
  private
  public :: DBSFMDSNAG

contains

  subroutine DBSFMDSNAG(IYEAR,SDBH,SHTH,SHTS,SVLH,SVLS,&
       &SDH,SDS,YRLAST,KODE)
    use DBSCASE_MOD, only: DBSCASE
    use VARCFG_MOD, only: CFG_MAXSP
    use DB_TRANSACTION_MOD, only: DB_BEGIN, DB_COMMIT, DB_ROLLBACK
    use DB_STATE_MOD, only: ISDET, IOUTDBREF, CASEID
    use PLOT_MOD, only: NPLT, FIAJSP, JSP, PLNJSP
    implicit none

    !     PURPOSE: TO POPULATE A DATABASE WITH THE DETAILED SNAG REPORT
    !              INFORMATION
    !     AUTH: S. REBAIN -- FMSC -- DECEMBER 2004
    !     INPUT:
    !              THE DETAILED SNAG OUTPUT FROM THE FIRE MODEL.
    !              1: AVERAGE SNAG DIAMETER FOR THE RECORD
    !              2: CURRENT HEIGHT OF HARD SNAGS
    !              3: CURRENT HEIGHT OF SOFT SNAGS
    !              4: CURRENT VOLUME OF HARD SNAGS
    !              5: CURRENT VOLUME OF SOFT SNAGS
    !              6: DENSITY OF HARD SNAGS
    !              7: DENSITY OF SOFT SNAGS
    !              8: YRLAST
    !              9: KODE FOR WHETHER THE REPORT ALSO DUMPS TO FILE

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
    integer :: IYEAR,iRet,KODE,YRDEAD,YRLAST,JYR,IDC,JCL
    integer :: ColNumber
    real    :: SDBH,SHTH,SHTS,SDH,SDS,SVLH,SVLS
    real*8  :: SDBHB,SHTHB,SHTSB,SDHB,SDSB,SDTB,SVLHB,SVLSB,SVLTB
    dimension SVLH(MAXSP,100,6), SVLS(MAXSP,100,6),&
         &SDBH(MAXSP,100,6), SHTH(MAXSP,100,6),SHTS(MAXSP,100,6),&
         &SDH(MAXSP,100,6), SDS(MAXSP,100,6)
    character(len=2000) :: SQLStmtStr
    character(LEN = 8) :: CSP1
    character(LEN = 8) :: CSP2
    character(LEN = 8) :: CSP3

    logical :: OWNS_TRANSACTION
    integer :: fsql3_tableexists,fsql3_exec,fsql3_bind_int,fsql3_prepare,fsql3_bind_double,&
         &fsql3_finalize,fsql3_step,fsql3_reset,fsql3_bind_text

    if (ISDET.eq.0) return
    if (ISDET.eq.2) KODE = 0

    call DBSCASE(1)

    OWNS_TRANSACTION = DB_BEGIN(IoutDBref)

    if (CFG_LMETRICVAR) then
       iRet = fsql3_tableexists(IoutDBref,&
            &"FVS_SnagDet_Metric"//CHAR(0))
    else
       iRet = fsql3_tableexists(IoutDBref,&
            &"FVS_SnagDet"//CHAR(0))
    end if
    if (iRet.eq.0) then
       if (CFG_LMETRICVAR) then
          SQLStmtStr = 'CREATE TABLE FVS_SnagDet_Metric ('//&
               &'CaseID text not null,'//&
               &'StandID text not null,'//&
               &'Year Int null,'//&
               &'SpeciesFVS    text null,'//&
               &'SpeciesPLANTS text null,'//&
               &'SpeciesFIA    text null,'//&
               &'DBH_Class int null,'//&
               &'Death_DBH real null,'//&
               &'Current_Ht_Hard real null,'//&
               &'Current_Ht_Soft real null,'//&
               &'Current_Vol_Hard real null,'//&
               &'Current_Vol_Soft real null,'//&
               &'Total_Volume real null,'//&
               &'Year_Died int null,'//&
               &'Density_Hard real null,'//&
               &'Density_Soft real null,'//&
               &'Density_Total real null);'//CHAR(0)
       else
          SQLStmtStr = 'CREATE TABLE FVS_SnagDet ('//&
               &'CaseID text not null,'//&
               &'StandID text not null,'//&
               &'Year Int null,'//&
               &'SpeciesFVS    text null,'//&
               &'SpeciesPLANTS text null,'//&
               &'SpeciesFIA    text null,'//&
               &'DBH_Class int null,'//&
               &'Death_DBH real null,'//&
               &'Current_Ht_Hard real null,'//&
               &'Current_Ht_Soft real null,'//&
               &'Current_Vol_Hard real null,'//&
               &'Current_Vol_Soft real null,'//&
               &'Total_Volume real null,'//&
               &'Year_Died int null,'//&
               &'Density_Hard real null,'//&
               &'Density_Soft real null,'//&
               &'Density_Total real null);'//CHAR(0)
       end if

       iRet = fsql3_exec(IoutDBref,SQLStmtStr)
       if (iRet .ne.0) then
          ISDET = 0
          call DB_ROLLBACK(IoutDBref,OWNS_TRANSACTION)
          return
       end if
    end if

    if (CFG_LMETRICVAR) then
       write(SQLStmtStr,*)'INSERT INTO FVS_SnagDet_Metric ',&
            &'(CaseID,StandID,Year,SpeciesFVS,SpeciesPLANTS,SpeciesFIA,',&
            &'DBH_Class,Death_DBH,',&
            &'Current_Ht_Hard,Current_Ht_Soft,Current_Vol_Hard,',&
            &'Current_Vol_Soft,Total_Volume,Year_Died,Density_Hard,',&
            &'Density_Soft,Density_Total) VALUES (''',&
            &CASEID,''',''',SQL_TEXT(NPLT),&
            &''',?,?,?,?,?,?,?,?,?,?,?,?,?,?,?);'//CHAR(0)
    else
       write(SQLStmtStr,*)'INSERT INTO FVS_SnagDet ',&
            &'(CaseID,StandID,Year,SpeciesFVS,SpeciesPLANTS,SpeciesFIA,',&
            &'DBH_Class,Death_DBH,',&
            &'Current_Ht_Hard,Current_Ht_Soft,Current_Vol_Hard,',&
            &'Current_Vol_Soft,Total_Volume,Year_Died,Density_Hard,',&
            &'Density_Soft,Density_Total) VALUES (''',&
            &CASEID,''',''',SQL_TEXT(NPLT),&
            &''',?,?,?,?,?,?,?,?,?,?,?,?,?,?,?);'//CHAR(0)
    end if
    iRet = fsql3_prepare(IoutDBref,SQLStmtStr)
    if (iRet .ne.0) then
       ISDET = 0
       call DB_ROLLBACK(IoutDBref,OWNS_TRANSACTION)
       return
    end if

    do JYR = 1,YRLAST
       do IDC = 1,CFG_MAXSP
          do JCL = 1,6

             SDTB = SDH(IDC,JYR,JCL) + SDS(IDC,JYR,JCL)
             if (SDTB .le.0) cycle
             YRDEAD = IYEAR - JYR + 1
             SDBHB = SDBH(IDC,JYR,JCL)
             SHTHB = SHTH(IDC,JYR,JCL)
             SHTSB = SHTS(IDC,JYR,JCL)
             SDHB = SDH (IDC,JYR,JCL)
             SDSB = SDS (IDC,JYR,JCL)
             SVLHB = SVLH(IDC,JYR,JCL)
             SVLSB = SVLS(IDC,JYR,JCL)
             SVLTB = SVLHB + SVLSB

             !             ASSIGN FVS, PLANTS AND FIA SPECIES CODES

             CSP1 = JSP(IDC)
             CSP2 = PLNJSP(IDC)
             CSP3 = FIAJSP(IDC)

             ColNumber = 1
             iRet = fsql3_bind_int(IoutDBref,ColNumber,IYEAR)

             ColNumber = ColNumber+1
             iRet = fsql3_bind_text(IoutDBref,ColNumber,CSP1,&
                  &len_trim(CSP1))

             ColNumber = ColNumber+1
             iRet = fsql3_bind_text(IoutDBref,ColNumber,CSP2,&
                  &len_trim(CSP2))

             ColNumber = ColNumber+1
             iRet = fsql3_bind_text(IoutDBref,ColNumber,CSP3,&
                  &len_trim(CSP3))

             ColNumber = ColNumber+1
             iRet = fsql3_bind_int(IoutDBref,ColNumber,JCL)

             ColNumber = ColNumber+1
             iRet = fsql3_bind_double(IoutDBref,ColNumber,SDBHB)

             ColNumber = ColNumber+1
             iRet = fsql3_bind_double(IoutDBref,ColNumber,SHTHB)

             ColNumber = ColNumber+1
             iRet = fsql3_bind_double(IoutDBref,ColNumber,SHTSB)

             ColNumber = ColNumber+1
             iRet = fsql3_bind_double(IoutDBref,ColNumber,SVLHB)

             ColNumber = ColNumber+1
             iRet = fsql3_bind_double(IoutDBref,ColNumber,SVLSB)

             ColNumber = ColNumber+1
             iRet = fsql3_bind_double(IoutDBref,ColNumber,SVLTB)

             ColNumber = ColNumber+1
             iRet = fsql3_bind_int(IoutDBref,ColNumber,YRDEAD)

             ColNumber = ColNumber+1
             iRet = fsql3_bind_double(IoutDBref,ColNumber,SDHB)

             ColNumber = ColNumber+1
             iRet = fsql3_bind_double(IoutDBref,ColNumber,SDSB)

             ColNumber = ColNumber+1
             iRet = fsql3_bind_double(IoutDBref,ColNumber,SDTB)

             iRet = fsql3_step(IoutDBref)
             iRet = fsql3_reset(IoutDBref)

          end do
       end do
    end do
    iRet = DB_COMMIT(IoutDBref,OWNS_TRANSACTION)
    iRet = fsql3_finalize(IoutDBref)
    if (iRet.ne.0) then
       ISDET = 0
    end if

    return

  end subroutine DBSFMDSNAG

end module DBSFMDSNAG_MOD
