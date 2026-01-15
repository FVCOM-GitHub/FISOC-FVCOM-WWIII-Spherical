MODULE FISOC_WM_MOD
  
CONTAINS
  
  SUBROUTINE FISOC_WM_setvm(comp, rc)
      
    CALL ESMF_LogWrite('WM_setvm', ESMF_LOGMSG_INFO)

    CALL ESMF_LogWrite('WM_setvm end', ESMF_LOGMSG_INFO)

    rc=ESMF_SUCCESS
  
  END SUBROUTINE FISOC_WM_setvm

  SUBROUTINE FISOC_WM_register(FISOC_WM, rc)
    
    rc = ESMF_FAILURE

    CALL ESMF_GridCompSetEntryPoint(FISOC_WM, ESMF_METHOD_INITIALIZE, &
         userRoutine=FISOC_WM_init_phase1, phase=1, rc=rc)
!         userRoutine=InitializeP0, phase=1, rc=rc)

    CALL ESMF_GridCompSetEntryPoint(FISOC_WM, ESMF_METHOD_INITIALIZE, &
         userRoutine=FISOC_WM_init_phase2, phase=2, rc=rc)
!         phaseLabelList=(/"IPDv03p1"/), userRoutine=InitializeP1, rc=rc)
    
   CALL ESMF_GridCompSetEntryPoint(FISOC_WM, ESMF_METHOD_RUN, &
         userRoutine=FISOC_WM_run, rc=rc)
!         userRoutine=ModelAdvance, rc=rc)
    
    CALL ESMF_GridCompSetEntryPoint(FISOC_WM, ESMF_METHOD_FINALIZE, &
         userRoutine=FISOC_WM_finalise, rc=rc)
!         userRoutine=Finalize, rc=rc)

    rc = ESMF_SUCCESS
 
  END SUBROUTINE FISOC_WM_register

  !------------------------------------------------------------------------------
  ! Initialisation is implemented in two stages.  The first stage is for independent 
  ! initialisation of the WM and the second stage occurrs after the OM has been 
  ! initialised, to allow inter-component consistency checks or use of the OM 
  ! state to complete WM initalisation.
  SUBROUTINE FISOC_WM_init_phase1(FISOC_WM, WM_ImpSt, WM_ExpSt, FISOC_clock, rc)

    rc = ESMF_FAILURE

    msg = "WM initialise started"

    CALL ESMF_GridCompGet(FISOC_WM, config=FISOC_config, vm=vm, rc=rc)
    ! if the WM and OM are on the same grid then the WM export field bundle is 
    ! used as the OM import field bundle
    CALL FISOC_ConfigDerivedAttribute(FISOC_config, WM_UseOMGrid, 'WM_UseOMGrid',rc)
    CALL FISOC_ConfigDerivedAttribute(FISOC_config, OM_UseWMGrid, 'OM_UseWMGrid',rc)

      WM_impFBname = "OM export fields"

    label = 'FISOC_WM_DerVars:' 
    CALL FISOC_getListFromConfig(FISOC_config, label, WM_DerVarList,rc=rc)

    CALL FISOC_ConfigDerivedAttribute(FISOC_config, WM_UseOMGrid, 'WM_UseOMGrid',rc)
    ! create empty field bundle
    WM_ExpFB = ESMF_FieldBundleCreate(name=WM_expFBname, rc=rc)
    
    ! The model-specific initialisation adds the WM vars to the field bundle.
    ! This is followed by adding non-model-specific derived variables. 

    IF (WM_UseOMGrid) THEN
      ! Get grid from field from field list from field bundle from state.
      CALL ESMF_StateGet(WM_ImpSt, WM_impFBname, OM_ExpFB, rc=rc)
      CALL ESMF_FieldBundleGet(OM_ExpFB, fieldCount=fieldCount, rc=rc)
      ALLOCATE(fieldList(fieldCount))
      CALL ESMF_FieldBundleGet(OM_ExpFB, fieldList=fieldList,rc=rc)
      CALL ESMF_FieldGet(FieldList(1), grid=OM_grid, rc=rc)
      
      ! We assign the WM_grid to the OM_grid.  This is not taking a copy, 
      ! but using the same object.
      WM_grid = OM_grid
      
    END IF
    
    CALL FISOC_WM_Wrapper_Init_Phase1(FISOC_config,vm,WM_ExpFB,WM_grid,rc=rc)
    CALL FISOC_populateFieldBundle(WM_DerVarList,WM_ExpFB,WM_grid,rc=rc)
    
    ! we only add the fields to the import state as a way of letting the coupler get hold of the 
    ! grid.  There must be a better way to do this. 
    ! [edit: there is now, see email from Gerhard Theurich]
    CALL ESMF_StateAdd(WM_ImpSt, (/WM_ExpFB/), rc=rc)
    CALL ESMF_StateAdd(WM_ExpSt, (/WM_ExpFB/), rc=rc)

    msg = "WM initialise phase 1 complete"

    rc = ESMF_SUCCESS

  END SUBROUTINE FISOC_WM_init_phase1


  !------------------------------------------------------------------------------
  SUBROUTINE FISOC_WM_init_phase2(FISOC_WM, WM_ImpSt, WM_ExpSt, FISOC_clock, rc)

    rc = ESMF_FAILURE

    CALL ESMF_GridCompGet(FISOC_WM, config=FISOC_config, vm=vm, rc=rc)
    CALL ESMF_StateGet(WM_ImpSt, WM_impFBname, WM_ImpFB, rc=rc)
    CALL ESMF_StateGet(WM_ExpSt, WM_expFBname, WM_ExpFB, rc=rc)
    CALL FISOC_WM_Wrapper_Init_Phase2(FISOC_config,vm,WM_ImpFB,WM_ExpFB,rc=rc)

    msg = "WM initialise phase 2 complete (allows the WM access to the OM initial state) "

    rc = ESMF_SUCCESS

  END SUBROUTINE FISOC_WM_init_phase2
  

  !------------------------------------------------------------------------------
  SUBROUTINE FISOC_WM_run(FISOC_WM, WM_ImpSt, WM_ExpSt, FISOC_clock, rc)

    rc = ESMF_FAILURE

    CALL ESMF_GridCompGet(FISOC_WM, config=FISOC_config, vm=vm, rc=rc)

!    CALL ESMF_VMGet(vm, localPet=localPet, rc=rc)

    CALL ESMF_ConfigGetAttribute(FISOC_config, verbose_coupling, label='verbose_coupling:', rc=rc)

    CALL ESMF_ConfigGetAttribute(FISOC_config,  WM_writeNetcdf, label='WM_writeNetcdf:', rc=rc)


    ! "AdvanceCount" gives the number of (OM) timesteps.  Use it to make NetCDF filename.
    CALL ESMF_ClockGet(FISOC_clock, advanceCount=advanceCount, rc=rc)
    ! extract field bundles from import and export states to send to model-specific wrapper

    CALL ESMF_StateGet(WM_ImpSt, WM_impFBname, WM_ImpFB, rc=rc)

    CALL ESMF_StateGet(WM_ExpSt, WM_expFBname, WM_ExpFB, rc=rc)
    
!!$    CALL FISOC_WM_calcDerivedFields_pre(WM_ExpFB,FISOC_config,FISOC_clock,rc)
!!$
!!$    CALL FISOC_WM_maskOMfields(FISOC_config,WM_ImpFB,WM_ExpFB,rc=rc)

    CALL FISOC_WM_Wrapper_Run(FISOC_config,vm,WM_ImpFB=WM_ImpFB, &
         WM_ExpFB=WM_ExpFB,rc_local=rc)

    CALL WM_NetcdfWrapper(FISOC_config,WM_writeNetcdf,WM_NCfreq,advanceCount, &
               WM_ExpFB=WM_ExpFB,WM_ImpFB=WM_ImpFB)   
!!$    CALL FISOC_WM_calcDerivedFields_post(WM_ExpFB,FISOC_config,FISOC_clock,rc)

    msg = "WM run complete for current timestep"
    
    rc = ESMF_SUCCESS

  END SUBROUTINE FISOC_WM_run


  !------------------------------------------------------------------------------
  SUBROUTINE FISOC_WM_finalise(FISOC_WM, WM_ImpSt, WM_ExpSt, FISOC_clock, rc)
    
    rc = ESMF_FAILURE

    msg = "WM finalise: destroy fields, bundles and mesh"

    CALL ESMF_GridCompGet(FISOC_WM, config=FISOC_config, vm=vm, rc=rc)

    CALL FISOC_ConfigDerivedAttribute(FISOC_config, WM_UseOMGrid, 'WM_UseOMGrid',rc)

    CALL FISOC_ConfigDerivedAttribute(FISOC_config, OM_UseWMGrid, 'OM_UseWMGrid',rc)

    CALL ESMF_VMBarrier(vm, rc=rc)
    
    CALL FISOC_WM_Wrapper_Finalize(FISOC_config,vm,rc=rc)

    ! destroy WM export fields
    CALL ESMF_StateGet(WM_ExpSt, WM_expFBname, WM_ExpFB, rc=rc)
       
    ! ...how many fields?...
    CALL ESMF_FieldBundleGet(WM_ExpFB, fieldCount=FieldCount, rc=rc)
    
    ! ... get list of fields from bundle.
    ALLOCATE(ExpFieldList(FieldCount))
    CALL ESMF_FieldBundleGet(WM_ExpFB, fieldList=ExpFieldList,rc=rc)

    DO ii = 1,FieldCount
       
       CALL ESMF_FieldGet(field=ExpFieldList(ii),name=name, rc=rc)
       
       CALL ESMF_FieldDestroy(ExpFieldList(ii), rc=rc)
    END DO
    
    DEALLOCATE(ExpFieldList)
    
    CALL ESMF_FieldBundleDestroy(WM_ExpFB, rc=rc)
    
    rc = ESMF_SUCCESS
    
  END SUBROUTINE FISOC_WM_finalise
  

 !------------------------------------------------------------------------------
  SUBROUTINE WM_NetcdfWrapper(FISOC_config,WM_writeNetcdf,WM_NCfreq,advanceCount,WM_ExpFB,WM_ImpFB)


    IF(WM_writeNetcdf) THEN
       
       SELECT CASE (WM_NCfreq)

       ! Writing out at all timesteps: write any field bundles we're given
       CASE("all")          
          IF (PRESENT(WM_ImpFB)) THEN
             msg = "Writing NetCDF output from FISOC on wave grid (WM import)"
             CALL ESMF_LogWrite(msg, logmsgFlag=ESMF_LOGMSG_INFO, &
                  line=__LINE__, file=__FILE__, rc=rc)
             WRITE (OutputFileName, "(A14,I0,A3)") "FISOC_WM_imp_t", advanceCount, ".nc"
             CALL FISOC_FB2NC(OutputFileName,WM_ImpFB,FISOC_config)
          END IF
          IF (PRESENT(WM_ExpFB)) THEN
             msg = "Writing NetCDF output from FISOC on wave grid (WM export)"
             CALL ESMF_LogWrite(msg, logmsgFlag=ESMF_LOGMSG_INFO, &
                  line=__LINE__, file=__FILE__, rc=rc)
             WRITE (OutputFileName, "(A14,I0,A3)") "FISOC_WM_exp_t", advanceCount, ".nc"
             CALL FISOC_FB2NC(OutputFileName,WM_ExpFB,FISOC_config)
          END IF

       ! Writing out at WM export timesteps: hopefully we're given both field bundles
       CASE("WM")
          IF (PRESENT(WM_ImpFB)) THEN
             IF (PRESENT(WM_ExpFB)) THEN
                msg = "Writing NetCDF output from FISOC on wave grid (WM imp and exp)"
                CALL ESMF_LogWrite(msg, logmsgFlag=ESMF_LOGMSG_INFO, &
                     line=__LINE__, file=__FILE__, rc=rc)
                WRITE (OutputFileName, "(A14,I0,A3)") "FISOC_WM_exp_t", advanceCount, ".nc"
                CALL FISOC_FB2NC(OutputFileName,WM_ExpFB,FISOC_config)
                WRITE (OutputFileName, "(A14,I0,A3)") "FISOC_WM_imp_t", advanceCount, ".nc"
                CALL FISOC_FB2NC(OutputFileName,WM_ImpFB,FISOC_config)
          ELSE
                msg = "WM_NCfreq=WM but we have only WM_ImpFB and not WM_ExpFB... :("
                CALL ESMF_LogWrite(msg, logmsgFlag=ESMF_LOGMSG_ERROR, &
                     line=__LINE__, file=__FILE__, rc=rc)
                CALL ESMF_Finalize(endflag=ESMF_END_ABORT)
             END IF
          END IF

       CASE DEFAULT
          msg = "WM_NCfreq value not recognised: "//WM_NCfreq
          CALL ESMF_LogWrite(msg, logmsgFlag=ESMF_LOGMSG_ERROR, &
               line=__LINE__, file=__FILE__, rc=rc)
          CALL ESMF_Finalize(endflag=ESMF_END_ABORT)

       END SELECT
       
    END IF
    
  END SUBROUTINE WM_NetcdfWrapper

  
END MODULE FISOC_WM_MOD
