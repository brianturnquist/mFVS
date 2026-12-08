!==========================!
!   dbsqlite : dbsingrow   !
!==========================!
! DBSQLITE $Id$
! Checked home of DBSINGROW (MOD11g). Internal callers import it from this
! module, so the compiler checks their arguments; dbsqlite/dbsingrow.f90 keeps
! the legacy external procedure.
module DBSINGROW_MOD
  use DB_TEXT_MOD, only: SQL_TEXT
  use VARCFG_MOD, only: CFG_LMETRICVAR
  implicit none
  private
  public :: DBSINGROW

contains

  subroutine DBSINGROW(IYEAR,INGROW,CSP,TPAIN)
    use DBSCASE_MOD, only: DBSCASE
    use VARCFG_MOD, only: CFG_MAXSP
    use DB_STATE_MOD, only: IOUTDBREF, IREG5, CASEID
    use PLOT_MOD, only: NPLT, FIAJSP, JSP, PLNJSP
    implicit none

    !     PURPOSE: TO POPULATE A DATABASE WITH REGENERATION INGROWTH
    !              SPECIES AND TPA INFORMATION.
    !     AUTH: M. SHETTLES -- FMSC -- AUGUST 2019

    ! Common blocks
    include 'PRGPRM.f90'

    ! Variables
    integer :: ColNumber,I,iret,IYEAR,IYEAR1
    real    :: INGROW,TPAIN
    double precision :: INGROW1,TPAIN1
    character(len=2000) :: SQLStmtStr
    character(len=2) :: CSP
    character(len=8) :: CSP1
    character(len=8) :: CSP2
    character(len=8) :: CSP3

    !OMMONS END

    integer :: fsql3_tableexists,fsql3_exec,fsql3_bind_int,fsql3_step,fsql3_prepare,fsql3_bind_double,&
         &fsql3_finalize,fsql3_bind_text

    if (IREG5.ne.1) return

    call DBSCASE(1)

    !     DEFINE TAABLENAME

    if (CFG_LMETRICVAR) then
       iRet = fsql3_tableexists(IoutDBref,&
            &'FVS_Regen_Ingrow_Metric'//CHAR(0))
    else
       iRet = fsql3_tableexists(IoutDBref,'FVS_Regen_Ingrow'//CHAR(0))
    end if

    !     SITE PREP SUMMARY

    if (iRet.eq.0) then
       if (CFG_LMETRICVAR) then
          SQLStmtStr = 'CREATE TABLE FVS_Regen_Ingrow_Metric('//&
               &'CaseID           text not null,'//&
               &'StandID          text not null,'//&
               &'Year             int  null,'//&
               &'IngrowthTotalTph real null,'//&
               &'SpeciesFVS       text null,'//&
               &'SpeciesPLANTS    text null,'//&
               &'SpeciesFIA       text null,'//&
               &'IngrowthTph      int  null);'//CHAR(0)
       else
          SQLStmtStr = 'CREATE TABLE FVS_Regen_Ingrow('//&
               &'CaseID           text not null,'//&
               &'StandID          text not null,'//&
               &'Year             int  null,'//&
               &'IngrowthTotalTpa real null,'//&
               &'SpeciesFVS       text null,'//&
               &'SpeciesPLANTS    text null,'//&
               &'SpeciesFIA       text null,'//&
               &'IngrowthTpa      int  null);'//CHAR(0)
       end if

       iRet = fsql3_exec(IoutDBref,SQLStmtStr)
       if (iRet .ne.0) then
          IREG5 = 0
          return
       end if
    end if

    if (CFG_LMETRICVAR) then
       write(SQLStmtStr,*)'INSERT INTO FVS_Regen_Ingrow_Metric',&
            &' (CaseID,StandID,Year,IngrowthTotalTph,',&
            &' SpeciesFVS,SpeciesPLANTS,SpeciesFIA,IngrowthTph)',&
            &' VALUES(''',CASEID,''',''',SQL_TEXT(NPLT),''',?,?,?,?,?,?);'
    else
       write(SQLStmtStr,*)'INSERT INTO FVS_Regen_Ingrow',&
            &' (CaseID,StandID,Year,IngrowthTotalTpa,',&
            &'SpeciesFVS,SpeciesPLANTS,SpeciesFIA,IngrowthTpa)',&
            &' VALUES(''',CASEID,''',''',SQL_TEXT(NPLT),''',?,?,?,?,?,?);'
       iRet = fsql3_prepare(IoutDBref,trim(SQLStmtStr)//CHAR(0))
    end if
    if (iRet .ne.0) then
       IREG5 = 0
       return
    end if

    !     ASSIGN FVS, PLANTS AND FIA SPECIES CODE

    do I = 1,CFG_MAXSP
       if (CSP .eq. JSP(I)) then
          CSP1 = JSP(I)
          CSP2 = PLNJSP(I)
          CSP3 = FIAJSP(I)
       end if
    end do

    !     ASSIGN REAL VALUES TO DOUBLE PRECISION VARS

    INGROW1 = INGROW
    TPAIN1 = TPAIN
    IYEAR1 = IYEAR

    ColNumber = 1
    iRet = fsql3_bind_int(IoutDBref,ColNumber,IYEAR1)
    ColNumber = ColNumber+1
    iRet = fsql3_bind_double(IoutDBref,ColNumber,INGROW1)
    ColNumber = ColNumber+1
    iRet = fsql3_bind_text(IoutDBref,ColNumber,CSP1,&
         &LEN_TRIM(CSP1))
    ColNumber = ColNumber+1
    iRet = fsql3_bind_text(IoutDBref,ColNumber,CSP2,&
         &LEN_TRIM(CSP2))
    ColNumber = ColNumber+1
    iRet = fsql3_bind_text(IoutDBref,ColNumber,CSP3,&
         &LEN_TRIM(CSP3))
    ColNumber = ColNumber+1
    iRet = fsql3_bind_double(IoutDBref,ColNumber,TPAIN1)
    iRet = fsql3_step(IoutDBref)
    iRet = fsql3_finalize(IoutDBref)
    if (iRet.ne.0) then
       IREG5 = 0
    end if
    return
  end subroutine DBSINGROW

end module DBSINGROW_MOD
