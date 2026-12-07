!==========================!
!   vdbsqlite : dbssumry   !
!==========================!
! VDBSQLITE $Id$
! AK, BM, CA, CI, CR, CS, EC, EM, IE, KT, LS, NC, NE, OC, OP, PN, SN, SO, TT,
! UT, WC, WS implementation of DBSSUMRY, DBSSUMRY2 (MOD12 + SP10), renamed
! DBSSUMRY_VDBSQLITE, DBSSUMRY2_VDBSQLITE. Each of these variants' BINDIMPL
! routine binds them to the dispatcher in dispatch/dbssumry_mod.f90 when the
! program is loaded; callers use the dispatcher. The bodies are unchanged.
module DBSSUMRY_VDBSQLITE_MOD
  use DB_TEXT_MOD, only: SQL_TEXT
  implicit none
  private
  public :: DBSSUMRY_VDBSQLITE, DBSSUMRY2_VDBSQLITE

contains

  subroutine DBSSUMRY_VDBSQLITE(IYEAR, IAGE, NPLT, ITPA, IBA,&
       &ISDI, ICCF, ITOPHT,FQMD, ITCUFT,&
       &IMCUFT, ISCUFT, IBDFT, IRTPA, IRTCUFT,&
       &IRMCUFT, IRSCUFT, IRBDFT, IATBA, IATSDI,&
       &IATCCF, IATTOPHT, FATQMD, IPRDLEN, IACC,&
       &IMORT, YMAI, IFORTP, ISZCL, ISTCL)
    use DBSCASE_MOD, only: DBSCASE
    use DBSSUMRYBIND_MOD, only: DBSSUMRYBIND
    use DB_STATE_MOD, only: ISUMARY, IOUTDBREF, CASEID
    implicit none

    !     PURPOSE: TO POPULATE A DATABASE WITH THE PROGNOSIS MODEL
    !              OUTPUT.

    ! Common blocks
    include 'PRGPRM.f90'

    ! Variables
    integer :: IYEAR,IAGE,IPRDLEN,IACC,IMORT,ITPA,IBA,ISDI,ICCF,ITOPHT,ITCUFT,IMCUFT,ISCUFT,IBDFT,IRTPA,&
         &IRTCUFT,IRMCUFT,IRSCUFT,IRBDFT,IATBA,IATSDI,IATCCF,IATTOPHT,IFORTP,ISZCL,ISTCL
    integer :: ColNumber,iRet
    double precision :: FQMDB,FATQMDB,YMAIB
    real    :: FQMD,FATQMD,YMAI
    character(len=2000) :: SQLStmtStr
    character(len=*) :: NPLT

    !OMMONS END

    integer :: fsql3_tableexists,fsql3_exec,fsql3_bind_int,fsql3_step,fsql3_prepare,fsql3_bind_double,&
         &fsql3_finalize,fsql3_addcolifabsent

    if (ISUMARY.ne.1) return

    call DBSCASE(1)

    !     DEFINE TABLENAME

    iRet = fsql3_tableexists(IoutDBref,'FVS_Summary'//CHAR(0))

    if (iRet.eq.0) then

       SQLStmtStr = 'CREATE TABLE FVS_Summary('//&
            &'CaseID text not null,'//&
            &'StandID text not null,'//&
            &'Year int,'//&
            &'Age int,'//&
            &'Tpa int,'//&
            &'BA int,'//&
            &'SDI int,'//&
            &'CCF int,'//&
            &'TopHt int,'//&
            &'QMD real,'//&
            &'TCuFt int,'//&
            &'MCuFt int,'//&
            &'SCuFt int,'//&
            &'BdFt int,'//&
            &'RTpa int,'//&
            &'RTCuFt int,'//&
            &'RMCuFt int,'//&
            &'RSCuFt int,'//&
            &'RBdFt int,'//&
            &'ATBA int,'//&
            &'ATSDI int,'//&
            &'ATCCF int,'//&
            &'ATTopHt int,'//&
            &'ATQMD real,'//&
            &'PrdLen int,'//&
            &'Acc int,'//&
            &'Mort int,'//&
            &'MAI real,'//&
            &'ForTyp int,'//&
            &'SizeCls int,'//&
            &'StkCls int);'//CHAR(0)

       iRet = fsql3_exec(IoutDBref,SQLStmtStr)
       if (iRet .ne.0) then
          ISUMARY = 0
          return
       end if
    end if

    !     CHECK TABLE FOR COLUMN(S) ADDED WITH NVB UPGRADE (2024)
    !     `SCuFt`,
    !     `RSCuFt`,
    !     TO ACCOUNT FOR ADDING TO DATABASE CREATED PROIR TO UPGRADE

    iRet = fsql3_addcolifabsent(IoutDBref,"FVS_Summary"//CHAR(0),&
         &"SCuFt"//CHAR(0),"int"//CHAR(0))

    iRet = fsql3_addcolifabsent(IoutDBref,"FVS_Summary"//CHAR(0),&
         &"RSCuFt"//CHAR(0),"int"//CHAR(0))

    !     ASSIGN REAL VALUES TO DOUBLE PRECISION VARS

    FQMDB = FQMD
    FATQMDB = FATQMD
    YMAIB = YMAI

    write(SQLStmtStr,*)'INSERT INTO FVS_Summary',&
         &' (CaseID,StandID,Year,Age,Tpa,',& !L1 C5
         &'BA,SDI,CCF,TopHt,QMD,',& !L2 C5
         &'TCuFt,MCuFt,SCuFt,BdFt,',& !L3 C4
         &'RTpa,RTCuFt,RMCuFt,RSCuFt,RBdFt,',& !L6 C5
         &'ATBA,ATSDI,ATCCF,ATTopHt,ATQMD,',& !L9 C5
         &'PrdLen,Acc,Mort,MAI,ForTyp,',& !L10 C5
         &'SizeCls,StkCls)',& !L11 C2
         &'VALUES(''',CASEID,''',''',SQL_TEXT(NPLT),''',?,?,?,',& !L1 = 5
         &'?,?,?,?,?,',& !L2 = 5
         &'?,?,?,?,',& !L3 = 4
         &'?,?,?,?,?,',& !L6 = 5
         &'?,?,?,?,?,',& !L9 = 5
         &'?,?,?,?,?,',& !L10 = 5
         &'?,?);' !L11 = 2

    iRet = fsql3_prepare(IoutDBref,trim(SQLStmtStr)//CHAR(0))
    if (iRet .ne.0) then
       ISUMARY = 0
       return
    end if

    ColNumber = 1
    call DBSSUMRYBIND(IoutDBref,ColNumber,iRet, &
         &IYEAR,IAGE,ITPA,IBA,ISDI,ICCF,ITOPHT,FQMDB)

    ColNumber = ColNumber+1
    iRet = fsql3_bind_int(IoutDBref,ColNumber,ITCUFT)

    ColNumber = ColNumber+1
    iRet = fsql3_bind_int(IoutDBref,ColNumber,IMCUFT)

    ColNumber = ColNumber+1
    iRet = fsql3_bind_int(IoutDBref,ColNumber,ISCUFT)

    ColNumber = ColNumber+1
    iRet = fsql3_bind_int(IoutDBref,ColNumber,IBDFT)

    ColNumber = ColNumber+1
    iRet = fsql3_bind_int(IoutDBref,ColNumber,IRTPA)

    ColNumber = ColNumber+1
    iRet = fsql3_bind_int(IoutDBref,ColNumber,IRTCUFT)

    ColNumber = ColNumber+1
    iRet = fsql3_bind_int(IoutDBref,ColNumber,IRMCUFT)

    ColNumber = ColNumber+1
    iRet = fsql3_bind_int(IoutDBref,ColNumber,IRSCUFT)

    ColNumber = ColNumber+1
    iRet = fsql3_bind_int(IoutDBref,ColNumber,IRBDFT)

    ColNumber = ColNumber+1
    iRet = fsql3_bind_int(IoutDBref,ColNumber,IATBA)

    ColNumber = ColNumber+1
    iRet = fsql3_bind_int(IoutDBref,ColNumber,IATSDI)

    ColNumber = ColNumber+1
    iRet = fsql3_bind_int(IoutDBref,ColNumber,IATCCF)

    ColNumber = ColNumber+1
    iRet = fsql3_bind_int(IoutDBref,ColNumber,IATTOPHT)

    ColNumber = ColNumber+1
    iRet = fsql3_bind_double(IoutDBref,ColNumber,FATQMDB)

    ColNumber = ColNumber+1
    iRet = fsql3_bind_int(IoutDBref,ColNumber,IPRDLEN)

    ColNumber = ColNumber+1
    iRet = fsql3_bind_int(IoutDBref,ColNumber,IACC)

    ColNumber = ColNumber+1
    iRet = fsql3_bind_int(IoutDBref,ColNumber,IMORT)

    ColNumber = ColNumber+1
    iRet = fsql3_bind_double(IoutDBref,ColNumber,YMAIB)

    ColNumber = ColNumber+1
    iRet = fsql3_bind_int(IoutDBref,ColNumber,IFORTP)

    ColNumber = ColNumber+1
    iRet = fsql3_bind_int(IoutDBref,ColNumber,ISZCL)

    ColNumber = ColNumber+1
    iRet = fsql3_bind_int(IoutDBref,ColNumber,ISTCL)

    iRet = fsql3_step(IoutDBref)
    iRet = fsql3_finalize(IoutDBref)
    if (iRet.ne.0) then
       ISUMARY = 0
    end if
    return
  end subroutine DBSSUMRY_VDBSQLITE

  subroutine DBSSUMRY2_VDBSQLITE
    use DBSCASE_MOD, only: DBSCASE
    use OUTCOM_MOD, only: IOSUM, OACC, OBFCUR, OBFREM, OCVCUR, OCVREM, OMCCUR, OMCREM, OMORT, &
         &ONTREM, OSCCUR, OSCREM, TRTPA, TRTCUFT, TRMCUFT, TRBDFT, TRSCUFT
    use SUMTAB_MOD, only: IBTAVH, IBTCCF, ISDI, ISDIAT, BCYMAI
    use DB_STATE_MOD, only: ISUMARY, IOUTDBREF, CASEID
    use OPCOM_MOD, only: TSTV1
    use PLOT_MOD, only: NPLT, ISTCL, ISZCL, ATAVD, ATAVH, ATBA, ATCCF, ATSDIX, ATTPA, BTSDIX, &
         &GROSPC, OLDBA, OLDTPA, ORMSQD, SDIAC, SDIAC2, SDIBC, SDIBC2
    use CONTRL_MOD, only: ICYC, NCYC, IY, ATDR016, ODR016
    implicit none

    !     PURPOSE: TO POPULATE A DATABASE WITH SUMMARY STATISTICS

    ! Common blocks
    include 'PRGPRM.f90'

    ! Variables
    integer :: IYEAR,ICCF,ITOPHT,IOSDI,IPRDLEN,IHRVC,IAGEOUT,IFRTP,SDIX,IZSDI,IRSDI
    double precision :: DPTPA,DPTPTPA,DPBA,DPQMD,DPTCUFT,DPTPTCUFT,DPMCUFT,DPTPMCUFT,DPBDFT,DPTPBDFT,&
         &DPACC,DPMORT,DPMAI,DPRTPA,DPRTCUFT,DPRMCUFT,DPRBDFT,DPSCUFT,DPTPSCUFT,DPRSCUFT,DPRELDEN,DPDR016
    integer :: ColNumber,iRet,I
    character(len=2000) :: SQLStmtStr
    character(len=20) :: TABLENAME

    integer :: fsql3_tableexists,fsql3_exec,fsql3_bind_int,fsql3_step,fsql3_prepare,fsql3_bind_double,&
         &fsql3_finalize,fsql3_addcolifabsent

    if (ISUMARY.ne.2) return

    IYEAR = IY(ICYC)
    IAGEOUT = IOSUM(2,ICYC)
    ICCF = IBTCCF(ICYC)
    ITOPHT = IBTAVH(ICYC)
    IOSDI = ISDI(ICYC)
    IZSDI = NINT(SDIBC2)
    IRSDI = NINT(SDIBC)
    DPTPA = OLDTPA/GROSPC
    DPBA = OLDBA/GROSPC
    DPQMD = ORMSQD
    DPDR016 = ODR016
    IHRVC = 0
    if (ICYC.gt.NCYC) then
       DPTCUFT = OCVCUR(7)/GROSPC
       DPMCUFT = OMCCUR(7)/GROSPC
       DPSCUFT = OSCCUR(7)/GROSPC
       DPBDFT = OBFCUR(7)/GROSPC
    else
       DPTCUFT = TSTV1(4)
       DPMCUFT = TSTV1(5)
       DPSCUFT = TSTV1(20)
       DPBDFT = TSTV1(6)
    end if
    DPTPTPA = DPTPA   + (TRTPA/GROSPC)
    DPTPTCUFT = DPTCUFT + (TRTCUFT/GROSPC)
    DPTPMCUFT = DPMCUFT + (TRMCUFT/GROSPC)
    DPTPSCUFT = DPSCUFT + (TRSCUFT/GROSPC)
    DPTPBDFT = DPBDFT  + (TRBDFT/GROSPC)
    DPRTPA = 0.
    DPRTCUFT = 0.
    DPRMCUFT = 0.
    DPRSCUFT = 0.
    DPRBDFT = 0.
    IPRDLEN = 0
    DPACC = 0.
    DPMORT = 0.
    IPRDLEN = IOSUM(14,ICYC)
    SDIX = NINT(BTSDIX)
    DPRELDEN = real(IOSDI)/BTSDIX
    if (ICYC.le.NCYC) then
       !       NO ACCCRETION OR MORTALITY ON LAST RECORD OF SUMMARY (END OF PROJECTION)
       DPACC = OACC(7)/GROSPC
       DPMORT = OMORT(7)/GROSPC
    end if
    DPMAI = BCYMAI(ICYC)
    IFRTP = IOSUM(18,ICYC) ! added 1/18/2014
    if (ICYC.le.NCYC) then
       DPRTPA = ONTREM(7)/GROSPC
       DPRTCUFT = OCVREM(7)/GROSPC
       DPRMCUFT = OMCREM(7)/GROSPC
       DPRSCUFT = OSCREM(7)/GROSPC
       DPRBDFT = OBFREM(7)/GROSPC
       if (DPRTPA.le.0.) then
          IPRDLEN = IOSUM(14,ICYC)
          DPACC = OACC(7)/GROSPC
          DPMORT = OMORT(7)/GROSPC
          DPMAI = BCYMAI(ICYC)
       else
          IHRVC = 1
       end if
    end if

    call DBSCASE(1)

    !     DEFINE TABLENAME

    TABLENAME = 'FVS_Summary2'

    iRet = fsql3_tableexists(IoutDBref,TRIM(TABLENAME)//CHAR(0))
    if (iRet.eq.0) then

       SQLStmtStr = 'CREATE TABLE '//TRIM(TABLENAME)//&
            &' (CaseID text not null,'//&
            &'StandID text not null,'//&
            &'Year int,'//&
            &'RmvCode int,'//&
            &'Age int,'//&
            &'Tpa real,'//&
            &'TPrdTpa real,'//&
            &'BA real,'//&
            &'SDI int,'//&
            &'ZeideSDI int,'//&
            &'ReinekeSDI int,'//&
            &'SDIMax int,'//&
            &'RDSDI real,'//&
            &'CCF int,'//&
            &'TopHt int,'//&
            &'QMD real,'//&
            &'GMD real,' //&
            &'TCuFt real,'//&
            &'TPrdTCuFt real,'//&
            &'MCuFt real,'//&
            &'TPrdMCuFt real,'//&
            &'SCuFt real,'//&
            &'TPrdSCuFt real,'//&
            &'BdFt real,'//&
            &'TPrdBdFt real,'//&
            &'RTpa real,'//&
            &'RTCuFt real,'//&
            &'RMCuFt real,'//&
            &'RSCuFt real,'//&
            &'RBdFt real,'//&
            &'PrdLen int,'//&
            &'Acc real,'//&
            &'Mort real,'//&
            &'MAI real,'//&
            &'ForTyp int,'//&
            &'SizeCls int,'//&
            &'StkCls int);'//CHAR(0)

       iRet = fsql3_exec(IoutDBref,SQLStmtStr)
       if (iRet .ne.0) then
          ISUMARY = 0
          return
       end if
    end if

    !     CHECK EXISTING TABLE FOR COLUMN(S) ADDED WITH NVB UPGRADE (2024)
    !     `SCuFt`,
    !     `TPrdSCuFt`,
    !     `RSCuFt`,
    !     TO ACCOUNT FOR ADDING TO DATABASE CREATED PROIR TO UPGRADE

    iRet = fsql3_addcolifabsent(IoutDBref,TRIM(TABLENAME)//CHAR(0),&
         &"SCuFt"//CHAR(0),"real"//CHAR(0))

    iRet = fsql3_addcolifabsent(IoutDBref,TRIM(TABLENAME)//CHAR(0),&
         &"TPrdSCuFt"//CHAR(0),"real"//CHAR(0))

    iRet = fsql3_addcolifabsent(IoutDBref,TRIM(TABLENAME)//CHAR(0),&
         &"RSCuFt"//CHAR(0),"real"//CHAR(0))

    iRet = fsql3_addcolifabsent(IoutDBref,TRIM(TABLENAME)//CHAR(0),&
         &"SDIMax"//CHAR(0),"int"//CHAR(0))

    iRet = fsql3_addcolifabsent(IoutDBref,TRIM(TABLENAME)//CHAR(0),&
         &"RDSDI"//CHAR(0),"real"//CHAR(0))

    iRet = fsql3_addcolifabsent(IoutDBref,TRIM(TABLENAME)//CHAR(0),&
         &"GMD"//CHAR(0),"real"//CHAR(0))

    iRet = fsql3_addcolifabsent(IoutDBref,TRIM(TABLENAME)//CHAR(0),&
         &"ZeideSDI"//CHAR(0),"int"//CHAR(0))

    iRet = fsql3_addcolifabsent(IoutDBref,TRIM(TABLENAME)//CHAR(0),&
         &"ReinekeSDI"//CHAR(0),"int"//CHAR(0))

    do I = 1,2
       if (IHRVC.eq.1) then
          DPTPTPA = DPTPTPA   - DPRTPA
          DPTPTCUFT = DPTPTCUFT - DPRTCUFT
          DPTPMCUFT = DPTPMCUFT - DPRMCUFT
          DPTPSCUFT = DPTPSCUFT - DPRSCUFT
          DPTPBDFT = DPTPBDFT  - DPRBDFT
       end if

       SQLStmtStr = 'INSERT INTO '//TRIM(TABLENAME)//&
            &' (CaseID,StandID,Year,RmvCode,Age,Tpa,TPrdTpa,BA,SDI,'//&
            &'ZeideSDI,ReinekeSDI,SDIMax,RDSDI,'//&
            &'CCF,TopHt,QMD,GMD,TCuFt,TPrdTCuFt,MCuFt,TPrdMCuFt,'//&
            &'SCuFt,TPrdSCuFt,BdFt,'//&
            &'TPrdBdFt,RTpa,RTCuFt,RMCuFt,RSCuFt,RBdFt,'//&
            &'PrdLen,Acc,Mort,MAI,ForTyp,SizeCls,StkCls'//&
            &")VALUES('"//CASEID//"','"//SQL_TEXT(NPLT)//"',?,?,?,?,?,?,?,"//&
            &'?,?,?,?,?,?,?,?,?,?,?,?,?,?,?,?,?,?,?,?,?,?,?,?,?,?,?,?);'&
            &//CHAR(0)

       iRet = fsql3_prepare(IoutDBref,SQLStmtStr)
       if (iRet .ne.0) then
          ISUMARY = 0
          return
       end if
       ColNumber = 1
       iRet = fsql3_bind_int(IoutDBref,ColNumber,IYEAR)
       ColNumber = ColNumber+1
       iRet = fsql3_bind_int(IoutDBref,ColNumber,IHRVC)
       ColNumber = ColNumber+1
       iRet = fsql3_bind_int(IoutDBref,ColNumber,IAGEOUT)
       ColNumber = ColNumber+1
       iRet = fsql3_bind_double(IoutDBref,ColNumber,DPTPA)
       ColNumber = ColNumber+1
       iRet = fsql3_bind_double(IoutDBref,ColNumber,DPTPTPA)
       ColNumber = ColNumber+1
       iRet = fsql3_bind_double(IoutDBref,ColNumber,DPBA)
       ColNumber = ColNumber+1
       iRet = fsql3_bind_int(IoutDBref,ColNumber,IOSDI)
       ColNumber = ColNumber+1
       iRet = fsql3_bind_int(IoutDBref,ColNumber,IZSDI)
       ColNumber = ColNumber+1
       iRet = fsql3_bind_int(IoutDBref,ColNumber,IRSDI)
       ColNumber = ColNumber+1
       iRet = fsql3_bind_int(IoutDBref,ColNumber,SDIX)
       ColNumber = ColNumber+1
       iRet = fsql3_bind_double(IoutDBref,ColNumber,DPRELDEN)
       ColNumber = ColNumber+1
       iRet = fsql3_bind_int(IoutDBref,ColNumber,ICCF)
       ColNumber = ColNumber+1
       iRet = fsql3_bind_int(IoutDBref,ColNumber,ITOPHT)
       ColNumber = ColNumber+1
       iRet = fsql3_bind_double(IoutDBref,ColNumber,DPQMD)
       ColNumber = ColNumber+1
       iRet = fsql3_bind_double(IoutDBref,ColNumber,DPDR016)
       ColNumber = ColNumber+1
       iRet = fsql3_bind_double(IoutDBref,ColNumber,DPTCUFT)
       ColNumber = ColNumber+1
       iRet = fsql3_bind_double(IoutDBref,ColNumber,DPTPTCUFT)
       ColNumber = ColNumber+1
       iRet = fsql3_bind_double(IoutDBref,ColNumber,DPMCUFT)
       ColNumber = ColNumber+1
       iRet = fsql3_bind_double(IoutDBref,ColNumber,DPTPMCUFT)
       ColNumber = ColNumber+1
       iRet = fsql3_bind_double(IoutDBref,ColNumber,DPSCUFT)
       ColNumber = ColNumber+1
       iRet = fsql3_bind_double(IoutDBref,ColNumber,DPTPSCUFT)
       ColNumber = ColNumber+1
       iRet = fsql3_bind_double(IoutDBref,ColNumber,DPBDFT)
       ColNumber = ColNumber+1
       iRet = fsql3_bind_double(IoutDBref,ColNumber,DPTPBDFT)
       ColNumber = ColNumber+1
       iRet = fsql3_bind_double(IoutDBref,ColNumber,DPRTPA)
       ColNumber = ColNumber+1
       iRet = fsql3_bind_double(IoutDBref,ColNumber,DPRTCUFT)
       ColNumber = ColNumber+1
       iRet = fsql3_bind_double(IoutDBref,ColNumber,DPRMCUFT)
       ColNumber = ColNumber+1
       iRet = fsql3_bind_double(IoutDBref,ColNumber,DPRSCUFT)
       ColNumber = ColNumber+1
       iRet = fsql3_bind_double(IoutDBref,ColNumber,DPRBDFT)
       ColNumber = ColNumber+1
       iRet = fsql3_bind_int(IoutDBref,ColNumber,IPRDLEN)
       ColNumber = ColNumber+1
       iRet = fsql3_bind_double(IoutDBref,ColNumber,DPACC)
       ColNumber = ColNumber+1
       iRet = fsql3_bind_double(IoutDBref,ColNumber,DPMORT)
       ColNumber = ColNumber+1
       iRet = fsql3_bind_double(IoutDBref,ColNumber,DPMAI)
       ColNumber = ColNumber+1
       iRet = fsql3_bind_int(IoutDBref,ColNumber,IFRTP)
       ColNumber = ColNumber+1
       iRet = fsql3_bind_int(IoutDBref,ColNumber,ISZCL)
       ColNumber = ColNumber+1
       iRet = fsql3_bind_int(IoutDBref,ColNumber,ISTCL)
       iRet = fsql3_step(IoutDBref)
       iRet = fsql3_finalize(IoutDBref)
       if (IHRVC.eq.0) exit
       IHRVC = 2
       IOSDI = ISDIAT(ICYC)
       IZSDI = NINT(SDIAC2)
       IRSDI = NINT(SDIAC)
       ICCF = NINT(ATCCF/GROSPC)
       ITOPHT = NINT(ATAVH)
       DPQMD = ATAVD
       DPDR016 = ATDR016
       DPBA = ATBA/GROSPC
       DPTPA = ATTPA/GROSPC
       DPTCUFT = MAX(0.,DPTCUFT-DPRTCUFT)
       DPMCUFT = MAX(0.,DPMCUFT-DPRMCUFT)
       DPSCUFT = MAX(0.,DPSCUFT-DPRSCUFT)
       DPBDFT = MAX(0.,DPBDFT -DPRBDFT)
       DPRTPA = 0.
       DPRTCUFT = 0.
       DPRMCUFT = 0.
       DPRSCUFT = 0.
       DPRBDFT = 0.
       SDIX = NINT(ATSDIX)
       DPRELDEN = real(IOSDI)/BTSDIX
    end do

    if (iRet.ne.0) then
       ISUMARY = 0
    end if
    return
  end subroutine DBSSUMRY2_VDBSQLITE

end module DBSSUMRY_VDBSQLITE_MOD
