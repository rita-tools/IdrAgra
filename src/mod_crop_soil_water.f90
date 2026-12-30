module mod_crop_soil_water
use mod_constants, only: dp
use mod_evapotranspiration
use mod_common, only: hourly_balance, spatial_info, wat_matrix
use mod_crop_phenology, only: crop_pars_matrices
implicit none

type :: capillary_rise_parameters
    logical :: enabled
    real(dp) :: root_depth, thickness, depth_under_rz ! depths [m]
    real(dp) :: a3, a4, b1, b2, b3, b4              ! capillary-rise model coefficients
end type capillary_rise_parameters

contains

subroutine solve_surface_lyr(bal, wat, pheno, info_spat, i, j, h_et0_hour, h_irr_hour, adj_perc)
    type(hourly_balance), intent(inout) :: bal
    type(wat_matrix), intent(in) :: wat
    type(crop_pars_matrices), intent(in) :: pheno
    type(spatial_info), intent(in) :: info_spat
    integer, intent(in) :: i, j
    real(dp), intent(in) :: h_et0_hour, h_irr_hour, adj_perc
    real(dp) :: h_min

    h_min = 0.5_dp * wat%layer(1)%h_wp(i,j) ! Half the storage at wilting point; consistent with FAO56.
                                            ! TODO: probably using h_res (like in layer2) would make more sense, though.

    call solve_layer_hourly_balance(bal%lyr(1)%h_soil(i,j), bal%h_inf(i,j), &
        & bal%lyr(1)%h_transp(i,j), bal%lyr(1)%h_transp_pot(i,j), &
        & bal%lyr(1)%h_perc(i,j), bal%h_pond_end(i,j), &
        & bal%k_s_dry(i,j), bal%k_s_sat(i,j), bal%k_s(i,j), &
        & pheno%k_cb(i,j), pheno%p_day(i,j), h_et0_hour, pheno%RF_e(i,j), &
        & wat%layer(1)%h_sat(i,j), wat%layer(1)%h_fc(i,j), wat%layer(1)%h_wp(i,j), &
        & wat%layer(1)%h_r(i,j), h_min, &
        & info_spat%k_sat(1)%mat(i,j), info_spat%fact_n(1)%mat(i,j), adj_perc, &
        & bal%n_iter(i,j,1), bal%splits_counter(i,j,1), &
        & h_net_irr=h_irr_hour, h_pond_start=bal%h_pond_start(i,j), &
        & kc_max=wat%kc_max(i,j), few=wat%few(i,j), h_rew=wat%wat1_rew(i,j), &
        & h_eva=bal%lyr(1)%h_eva(i,j), h_eva_pot=bal%lyr(1)%h_eva_pot(i,j), &
        & k_e=bal%k_e(i,j), k_r=bal%k_r(i,j))
end subroutine solve_surface_lyr

subroutine solve_lower_lyr(bal, wat, pheno, info_spat, i, j, h_et0_hour, k_sat, fatt_n, &
                         & adj_perc, thickness, depth_under_rz, caprise_enabled         )
    type(hourly_balance), intent(inout) :: bal
    type(wat_matrix), intent(in) :: wat
    type(crop_pars_matrices), intent(in) :: pheno
    type(spatial_info), intent(in) :: info_spat
    integer, intent(in) :: i, j
    real(dp), intent(in) :: h_et0_hour, k_sat, fatt_n, adj_perc, thickness, depth_under_rz
    logical, intent(in) :: caprise_enabled
    real(dp) :: h_min, h_perc_max
    type(capillary_rise_parameters) :: rise_pars

    h_min = wat%layer(2)%h_r(i,j) ! Residual water storage

    h_perc_max = ((wat%layer(2)%h_sat(i,j) - wat%layer(2)%h_fc(i,j)) / thickness) * depth_under_rz
    rise_pars = capillary_rise_parameters( &
        & enabled=caprise_enabled, root_depth=pheno%d_r(i,j), &
        & thickness=thickness, depth_under_rz=depth_under_rz, &
        & a3=info_spat%a3%mat(i,j), a4=info_spat%a4%mat(i,j), &
        & b1=info_spat%b1%mat(i,j), b2=info_spat%b2%mat(i,j), &
        & b3=info_spat%b3%mat(i,j), b4=info_spat%b4%mat(i,j))
    call solve_layer_hourly_balance(bal%lyr(2)%h_soil(i,j), bal%lyr(1)%h_perc(i,j), &
        & bal%lyr(2)%h_transp(i,j), bal%lyr(2)%h_transp_pot(i,j), &
        & bal%lyr(2)%h_perc(i,j), bal%h_rise(i,j), &
        & bal%k_s_dry(i,j), bal%k_s_sat(i,j), bal%k_s(i,j), &
        & pheno%k_cb(i,j), pheno%p_day(i,j), h_et0_hour, pheno%RF_t(i,j), &
        & wat%layer(2)%h_sat(i,j), wat%layer(2)%h_fc(i,j), wat%layer(2)%h_wp(i,j), &
        & wat%layer(2)%h_r(i,j), h_min, &
        & k_sat, fatt_n, adj_perc, &
        & bal%n_iter(i,j,2), bal%splits_counter(i,j,2), &
        & h_perc_max=h_perc_max, h_caprise=bal%h_caprise(i,j), &
        & rise_pars=rise_pars, h_eva_pot=bal%lyr(1)%h_eva_pot(i,j))
end subroutine solve_lower_lyr

function cap_rise(sr, depth_under_rz, &
    & theta_act, theta_fc, theta_wp, &
    & transp_pot, eva_pot, &
    & a3, a4, b1, b2, b3, b4)
    ! Capillary rise model
    ! Reference:
    ! Liu, Pereira, Fernando, 2006
    ! Fluxes through the bottom boundary of the root zone in silty soils: Parametric approaches to estimate groundwater contribution and percolation
    ! Agricultural water management 84(2006):27-40

    real(dp),intent(in)::sr                 ! root zone depth (Sr) [m]
    real(dp),intent(in)::depth_under_rz      ! water table under root zone depth [m]

    ! Theta values in this function are dimensionless
    real(dp),intent(in)::theta_act           ! actual water content [-]
    real(dp),intent(in)::theta_fc            ! water content at field capacity [-]
    real(dp),intent(in)::theta_wp            ! water content at wilting point [-]

    real(dp),intent(in)::transp_pot          ! potential transpiration [mm/h]
    real(dp),intent(in)::eva_pot            ! potential evaporation [mm/h]

    real(dp),intent(in)::a3                 ! a3 value (Tables 5 & 7) [-]
    real(dp),intent(in)::a4                 ! a4 value (Tables 5 & 7) [-]
    real(dp),intent(in)::b1                 ! b1 value (Tables 5 & 7) [-]
    real(dp),intent(in)::b2                 ! b2 value (Tables 5 & 7) [-]
    real(dp),intent(in)::b3                 ! b3 value (Tables 5 & 7) [-]
    real(dp),intent(in)::b4                 ! b4 value (Tables 5 & 7) [-]

    real(dp)::cap_rise                      ! capillary rise (output) [mm/h]

    real(dp)::theta_wc                       ! critical soil water storage [-]
    real(dp)::theta_ss                       ! steady soil water storage [-]

    real(dp)::dwc                           ! critical groundwater depth [m]
    real(dp)::h_cap_pot                     ! potential capillary flux [mm/h]

    ! Soil water storage
    theta_wc = theta_fc*(1.+depth_under_rz)**b1                         ! Eq. 4
    theta_ss = 1.1*(theta_fc+theta_wp)/2. * (1+depth_under_rz)**b2      ! Eq. 5

    ! Critical groundwater depth (Eq. 6)
    if(transp_pot+eva_pot<=4./24.)then                               ! (if ET <= 4 mm d-1)
        dwc = a3*(transp_pot+eva_pot)*24.+b3+(-1.+sr) !EAC: adjust dwc if sr < 1
    else
        dwc =(a3*4.+b3) +(-1.+sr) ! EAC: in original paper is 1.4 but it is a general form
    end if

    ! Potential capillary flux (Eq. 7)
    h_cap_pot = (a4*(1+depth_under_rz)**b4)/24.
    if (transp_pot>0) then
        h_cap_pot = min(transp_pot, h_cap_pot) ! TODO: check --> apply only to crop
        ! if(1+depth_under_rz <= dwc)  gmax = max(transp_pot,gmax)
        if (1 + depth_under_rz <= dwc)  h_cap_pot = transp_pot
    end if

    cap_rise = h_cap_pot

    ! Capillary rise (Eq. 9)
    if(theta_act < theta_ss)then
        cap_rise = h_cap_pot
    else if(theta_act < theta_wc) then
        cap_rise = h_cap_pot*(theta_wc-theta_act)/(theta_wc-theta_ss)
    else
        cap_rise = 0.
    end if

end function cap_rise

function percolation_first_layer(theta_act,theta_r, theta_fc, theta_sat, k_sat, fatt_n)
    ! Percolation model suggested by %CG% Apr 2024

    real(dp),intent(in)::theta_act           ! actual water content [m3/m3 or mm]
    real(dp),intent(in)::theta_r             ! residual water content [m3/m3 or mm]
    real(dp),intent(in)::theta_fc            ! water content at field capacity [m3/m3 or mm]
    real(dp),intent(in)::theta_sat           ! saturated water content [m3/m3 or mm]

    !real(dp),intent(in)::et_first            ! evapotranspiration from the 1st layer

    real(dp),intent(in)::k_sat              ! saturated hydraulic conductivity [cm/h]
    real(dp),intent(in)::fatt_n             ! Brooks & Corey curve fitting parameter [-]
    real(dp)::k_uns                         ! hydraulic conductivity at unsaturated condition [cm/h]
    real(dp)::percolation_first_layer       ! percolation in selected time frame - (sub)hourly [mm/h]

    k_uns = k_sat*((theta_act-theta_r)/(theta_sat-theta_r))**fatt_n

    !print*, 'h_act:', theta_act,'h_fc:',theta_fc,'h_sat:',theta_sat !FAKE

    if(theta_act <= theta_r)then
        percolation_first_layer = 0.
    else if(theta_act > theta_sat)then
        percolation_first_layer=(theta_act-theta_fc) ! all the water above fc is percolation
    else if(theta_act > theta_fc)then
        percolation_first_layer=(theta_act-theta_fc) ! all the water above fc is percolation
    else
        percolation_first_layer = k_uns*10 ! theta_act < theta_fc
    end if

end function percolation_first_layer

function percolation(adj_perc_par,theta_act,theta_r,theta_sat,k_sat, fatt_n)
    ! Percolation model
    ! Reference:
    ! Brooks, Corey, 1966
    ! Properties of porous media affecting fluid flow
    ! J. Irr. Drain. Div. 92(1966):61-88

    real(dp),intent(in)::theta_act          ! actual water content [m3/m3 or mm]
    real(dp),intent(in)::theta_r            ! residual water content [m3/m3 or mm]
    real(dp),intent(in)::theta_sat          ! saturated water content [m3/m3 or mm]

    real(dp),intent(in)::k_sat              ! saturated hydraulic conductivity [cm/h]
    real(dp),intent(in)::fatt_n             ! Brooks & Corey curve fitting parameter [-]
    real(dp),intent(in)::adj_perc_par       ! factor that takes into account irrigation method and days spent from last irrigation [-]
    real(dp)::percolation                   ! percolation in selected time frame - (sub)hourly [mm/h]

    if(theta_act < theta_r)then
        percolation=0.
    else if(theta_act>= theta_sat)then
        percolation=k_sat*10                                                    ! cm/h -> mm/h
    else
    ! if ((teta_act >= teta_r_mm) .and. (teta_act < por_mm))
        percolation=k_sat*(((theta_act-theta_r)/(theta_sat-theta_r))**(fatt_n))*10  ! Brooks & Corey; cm/h -> mm/h
    end if

    ! Adjusted percolation
    percolation=percolation*adj_perc_par! TODO: %CG% not consider adj_perc_par
end function percolation

recursive subroutine solve_layer_hourly_balance(h_soil, h_in_above, h_transp, h_transp_pot, h_perc, h_surplus,      &
                                              & k_stress_dry, k_stress_sat, hks, k_cb, p_day, h_et0, root_fraction, &
                                              & h_sat, h_fc, h_wp, h_r, h_min, k_sat, fatt_n, adj_perc_par, n_iter, &
                                              & splits_counter, h_eva_pot, h_net_irr, h_pond_start, kc_max, few,    &
                                              & h_rew, h_eva, k_e, k_r, h_perc_max, h_caprise, rise_pars            )
    ! Water depths and flux amounts are in mm per (sub)step.
    real(dp), intent(inout) :: h_soil        ! layer water storage before and after the solve [mm]
    real(dp), intent(inout) :: h_eva_pot     ! potential evaporation [mm], written by layer 1 and read by layer 2 in caprise calculation
    real(dp), intent(in) :: h_in_above       ! water percolating/infiltrating into the layer [mm]
    real(dp), intent(in) :: k_cb             ! basal crop coefficient [-]
    real(dp), intent(in) :: p_day            ! daily depletion fraction [-]
    real(dp), intent(in) :: h_et0            ! reference evapotranspiration [mm]
    real(dp), intent(in) :: root_fraction    ! fraction of active roots in the layer [-]
    real(dp), intent(in) :: h_sat            ! storage at saturation [mm]
    real(dp), intent(in) :: h_fc             ! storage at field capacity [mm]
    real(dp), intent(in) :: h_wp             ! storage at wilting point [mm]
    real(dp), intent(in) :: h_r              ! residual storage for the conductivity curve [mm]
    real(dp), intent(in) :: h_min            ! minimum storage allowed by the solver [mm]
    real(dp), intent(in) :: k_sat            ! saturated conductivity [cm/h], scaled on splits
    real(dp), intent(in) :: fatt_n           ! Brooks?Corey conductivity exponent [-]
    real(dp), intent(in) :: adj_perc_par     ! irrigation-dependent percolation adjustment [-]
    real(dp), intent(out) :: h_transp        ! actual transpiration [mm]
    real(dp), intent(out) :: h_transp_pot    ! potential transpiration [mm]
    real(dp), intent(out) :: h_perc          ! percolation leaving the layer [mm]
    real(dp), intent(out) :: h_surplus       ! saturation excess for ponding or upward routing [mm]
    real(dp), intent(out) :: k_stress_dry    ! water scarcity stress coefficient [-]
    real(dp), intent(out) :: k_stress_sat    ! water saturation stress coefficient [-]
    real(dp), intent(out) :: hks             ! combined water stress coefficient [-]
    integer, intent(out) :: n_iter           ! maximum iteration count among accepted substeps
    integer, intent(inout) :: splits_counter ! counts subdivisions, starting at one

    ! Only for surface layer
    real(dp), optional, intent(in) :: h_net_irr    ! irrigation reaching the soil [mm]
    real(dp), optional, intent(in) :: h_pond_start ! surface ponding entering the step [mm]
    real(dp), optional, intent(in) :: kc_max       ! maximum crop coefficient [-]
    real(dp), optional, intent(in) :: few          ! exposed and wetted soil fraction [-]
    real(dp), optional, intent(in) :: h_rew        ! storage threshold for unrestricted evaporation [mm]
    real(dp), optional, intent(out) :: h_eva       ! actual soil evaporation [mm]
    real(dp), optional, intent(out) :: k_e         ! actual soil evaporation coefficient [-]
    real(dp), optional, intent(out) :: k_r         ! soil evaporation reduction coefficient [-]

    ! Only for lower layer
    real(dp), optional, intent(in) :: h_perc_max ! drainage limit below the root zone [mm]
    real(dp), optional, intent(out) :: h_caprise ! capillary rise from groundwater [mm]
    type(capillary_rise_parameters), optional, intent(in) :: rise_pars ! groundwater geometry and model coefficients

    integer, parameter :: n_max = 20        ! iteration limit before subdivision
    integer, parameter :: k_max = 2         ! number of equal substeps per subdivision
    real(dp), parameter :: converg = 0.0001 ! storage tolerance between consecutive trials [mm]

    real(dp) :: h_soil0                    ! starting storage for this call [mm]
    real(dp) :: h_soil_old                 ! previous iteration storage [mm]
    real(dp) :: h_soil_mean                ! representative storage used to evaluate fluxes [mm]
    real(dp) :: h_soil_new                 ! current iteration storage [mm]
    real(dp) :: h_delta                    ! absolute storage change between trials [mm]

    logical :: surface, use_caprise, converged, saturation_doublecheck
    integer :: n, k, sub_iter

    real(dp) :: h_irr                      ! irrigation supplied to the surface during this step [mm]
    real(dp) :: h_pond                     ! ponding supplied to the current step or half-step [mm]
    real(dp) :: h_cap                      ! trial capillary rise or accepted substep total [mm]

    ! Fluxes and stress diagnostics for one recursive substep
    real(dp) :: sub_eva, sub_eva_pot, sub_transp, sub_transp_pot, sub_perc
    real(dp) :: sub_surplus, sub_cap, sub_stress_dry, sub_stress_sat, sub_hks

    surface = present(kc_max)
    h_irr = 0._dp
    h_pond = 0._dp
    if (surface) then
        h_irr = h_net_irr
        h_pond = h_pond_start
    end if

    use_caprise = .false.
    if (present(rise_pars)) use_caprise = rise_pars%enabled .and. k_cb > 0._dp

    h_soil0 = h_soil
    h_soil_old = h_soil0
    h_soil_mean = h_soil0

    converged = .false.
    saturation_doublecheck = .false.
    do n = 1, n_max
        if (surface) then
            call evaporation(h_soil_mean, h_rew, h_wp, kc_max, few, k_e, k_cb, h_et0, h_eva, h_eva_pot, k_r)
        end if

        call calculate_water_stresses(h_soil_mean, h_fc, h_wp, p_day, k_stress_dry, k_stress_sat)
        hks = min(k_stress_dry, k_stress_sat)
        call transpiration(k_cb, root_fraction, h_transp, h_transp_pot, hks, h_et0)

        h_cap = 0._dp
        if (use_caprise) then
            h_cap = cap_rise(rise_pars%root_depth, rise_pars%depth_under_rz, h_soil_mean/(rise_pars%thickness*1000),      &
                           & h_fc/(rise_pars%thickness*1000), h_wp/(rise_pars%thickness*1000), k_cb * h_et0,              &
                           & h_eva_pot, rise_pars%a3, rise_pars%a4, rise_pars%b1, rise_pars%b2, rise_pars%b3, rise_pars%b4)
        end if

        if (h_cap > 0._dp) then
            h_perc = 0._dp
        else
            h_perc = percolation(adj_perc_par, h_soil_mean, h_r, h_sat, k_sat, fatt_n)
        end if
        if (present(h_perc_max)) h_perc = min(h_perc, h_perc_max)

        if (surface) then
            h_soil_new = h_soil0 + (h_in_above+h_irr+h_pond) - h_eva - h_perc - h_transp
        else
            h_soil_new = h_soil0 + h_in_above - h_transp - h_perc + h_cap
        end if

        h_surplus = 0._dp
        if (h_soil_new >= h_sat) then
            h_surplus = h_soil_new - h_sat
            h_soil_new = h_sat
        else if (h_soil_new <= h_min) then
            h_perc = h_perc + (h_soil_new - h_min)
            h_soil_new = h_min
        end if

        if (saturation_doublecheck) then
            converged = abs(h_soil_new - h_sat) <= converg
            exit ! Early time-step halving
        end if

        h_delta = abs(h_soil_new-h_soil_old)
        if (h_delta <= converg) then
            !%PS%: if this iteration ended at h_sat, but we recently had a drier trial, require one additional iteration.
            !      If this additional iteration fails, go straight to time-step halving.
            if (h_soil_new == h_sat .and. h_soil_mean < (h_soil0 + h_sat) * 0.5_dp) then
                saturation_doublecheck = .true.
            else
                converged = .true.
                exit
            end if
        end if
        h_soil_mean = ((h_soil_new+h_soil_old)*0.5+h_soil0)*0.5
        h_soil_old = h_soil_new
    end do

    ! Maximum number of iterations reached: timestep is split
    if (.not. converged) then
        splits_counter = splits_counter + 1
        if (surface) then
            h_eva = 0._dp
            h_eva_pot = 0._dp
        else
            sub_eva_pot = h_eva_pot/k_max
        end if
        h_transp = 0._dp
        h_transp_pot = 0._dp
        h_perc = 0._dp
        h_surplus = 0._dp
        h_cap = 0._dp
        n = 0

        do k = 1, k_max
            call solve_layer_hourly_balance(h_soil, h_in_above/k_max, sub_transp, sub_transp_pot, sub_perc, sub_surplus,   &
                                          & sub_stress_dry, sub_stress_sat, sub_hks, k_cb, p_day, h_et0/k_max,             &
                                          & root_fraction, h_sat, h_fc, h_wp, h_r, h_min, k_sat/k_max, fatt_n,             &
                                          & adj_perc_par, sub_iter, splits_counter, sub_eva_pot, h_net_irr=h_irr/k_max,    &
                                          & h_pond_start=h_pond, kc_max=kc_max, few=few, h_rew=h_rew, h_eva=sub_eva,       &
                                          & k_e=k_e, k_r=k_r, h_perc_max=h_perc_max, h_caprise=sub_cap, rise_pars=rise_pars)

            if (surface) then
                h_pond = sub_surplus ! All of the pond attempts to infliltrate; what couldn't "fit" into layer 1 is added back on top
                h_surplus = sub_surplus
                h_eva = h_eva + sub_eva
                h_eva_pot = h_eva_pot + sub_eva_pot
            else
                h_surplus = h_surplus + sub_surplus
                h_cap = h_cap + sub_cap
                hks = sub_hks
            end if

            h_transp = h_transp + sub_transp
            h_transp_pot = h_transp_pot + sub_transp_pot
            h_perc = h_perc + sub_perc
            n = max(sub_iter, n)
        end do
        h_soil_new = h_soil
    end if

    h_soil = h_soil_new
    n_iter = n
    if (present(h_caprise)) h_caprise = h_cap
end subroutine solve_layer_hourly_balance

end module
