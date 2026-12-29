! translate --> OK

module mod_common
use mod_constants, only: dp
use mod_grid
implicit none

type layer_balance_matrices
    real(dp) ,dimension(:,:), allocatable :: thickness      ! layer thickness [m]
    real(dp) ,dimension(:,:), allocatable :: h_soil         ! water storage [mm]
    real(dp) ,dimension(:,:), allocatable :: t_soil         ! volumetric water content [m3/m3]
    real(dp) ,dimension(:,:), allocatable :: h_transp_act   ! actual transpiration [mm]
    real(dp) ,dimension(:,:), allocatable :: h_transp_pot   ! potential transpiration [mm]
    real(dp) ,dimension(:,:), allocatable :: h_perc         ! percolation leaving the layer [mm]
    real(dp), dimension(:,:), allocatable :: h_eva          ! actual evaporation [mm]
    real(dp), dimension(:,:), allocatable :: h_eva_pot      ! potential evaporation [mm]
end type layer_balance_matrices

type balance_matrices
    type(layer_balance_matrices)::lyr(2)
    real(dp) ,dimension(:,:), allocatable :: h_raw          ! profile water content when RAW is fully depleted [mm]
    real(dp) ,dimension(:,:), allocatable :: h_irr_thresh   ! profile water content threshold below which general irrigation is triggered [mm]
    real(dp) ,dimension(:,:), allocatable :: h_priv_thresh  ! profile water content threshold below which private-source irrigation is triggered [mm]
    real(dp) ,dimension(:,:), allocatable :: h_interc       ! interception [mm]
    real(dp) ,dimension(:,:), allocatable :: h_pond         ! surface ponding [mm]
    real(dp) ,dimension(:,:), allocatable :: h_inf          ! infiltration [mm]
    real(dp) ,dimension(:,:), allocatable :: h_runoff       ! runoff [mm]
    real(dp) ,dimension(:,:), allocatable :: h_eff_rain     ! effective rainfall [mm]
    real(dp) ,dimension(:,:), allocatable :: h_net_av_water ! water available for infiltration after runoff [mm]
    real(dp) ,dimension(:,:), allocatable :: h_gross_av_water!precipitation plus above-canopy irrigation [mm]
    real(dp) ,dimension(:,:), allocatable :: k_s            ! profile water stress coefficient [-]
    real(dp) ,dimension(:,:), allocatable :: depth_under_rz ! water-table depth below root zone [m]
    real(dp) ,dimension(:,:), allocatable :: h_caprise      ! capillary rise into the root zone [mm]
    real(dp) ,dimension(:,:), allocatable :: h_rise         ! rise from layer 2 to layer 1 [mm]
end type balance_matrices

type hourly_balance
    type(layer_balance_matrices) :: lyr(2)                  ! soil water storage and hourly fluxes by layer
    ! dimension(row, column):
    real(dp), dimension(:,:), allocatable :: h_pond_start   ! surface ponding at the start of the hour [mm]
    real(dp), dimension(:,:), allocatable :: h_pond_end     ! surface ponding at the end of the hour [mm]
    real(dp), dimension(:,:), allocatable :: h_inf          ! hourly infiltration supplied to layer 1 [mm]
    real(dp), dimension(:,:), allocatable :: h_caprise      ! hourly capillary rise from groundwater into layer 2 [mm]
    real(dp), dimension(:,:), allocatable :: h_rise         ! hourly saturation excess returned from layer 2 to layer 1 [mm]
    real(dp), dimension(:,:), allocatable :: k_e            ! actual soil evaporation coefficient [-]
    real(dp), dimension(:,:), allocatable :: k_r            ! soil evaporation reduction coefficient [-]
    real(dp), dimension(:,:), allocatable :: k_s_dry        ! water scarcity stress coefficient [-]
    real(dp), dimension(:,:), allocatable :: k_s_sat        ! water saturation stress coefficient [-]
    real(dp), dimension(:,:), allocatable :: k_s            ! combined water stress coefficient [-]
    ! dimension(row, column, layer):
    integer, dimension(:,:,:), allocatable :: n_iter        ! solver iterations attempted at the substep before convergence
    integer, dimension(:,:,:), allocatable :: splits_counter! starts at one, incremented each time a step is split
end type hourly_balance

type moisture               ! Moisture indicates in this case the relative water content [m^3/m^3]
    type(grid_r)::wp        ! Soil moisture at wilting point
    type(grid_r)::fc        ! Soil moisture at field capacity
    type(grid_r)::old       ! Soil moisture at time step -1
    type(grid_r)::sat       ! Soil moisture at saturation
    type(grid_r)::r         ! Residual soil moisture
end type moisture

type spatial_info
    type(grid_i)::domain                        ! Domain - skipping not simulated soil uses
    type(grid_i)::backup_domain                 ! Domain - all soil uses
    type(grid_i)::soil_use_id                   ! id of soil uses
    type(grid_i)::drainage                      ! drainage (CN) TODO: check the use
    type(grid_i)::irr_unit_id                   ! id of the irrigation units
    type(grid_r)::eff_met                       ! efficiency of the irrigation method TODO: actually it should derive from irrigation parameters
    type(grid_r)::eff_net                       ! efficiency of the distribution network
    type(grid_r)::slope                         ! Slope required by CN correction
    type(moisture), dimension(2) :: theta       ! Soil moisture component for the 1st and 2nd layer
    type(grid_r), dimension(2) :: k_sat         ! Hydralic conductivity for the 1st and 2nd layer
    type(grid_r), dimension(2) :: fact_n        ! Brooks & Corey curve fitting parameter [-]
    type(grid_i)::hydr_gr                       ! hydrological group (CN method)
    type(grid_i)::irr_meth_id                   ! id of the irrigation method
    type(grid_r)::wat_tab                       ! Water table
    type(grid_r)::a3                            ! capillary rise model parameter
    type(grid_r)::a4                            ! capillary rise model parameter
    type(grid_r)::b1                            ! capillary rise model parameter
    type(grid_r)::b2                            ! capillary rise model parameter
    type(grid_r)::b3                            ! capillary rise model parameter
    type(grid_r)::b4                            ! capillary rise model parameter
    type(grid_r),dimension(:),pointer::weight_ws! weights of weather stations
    type(grid_r),dimension(2)::a_perc           ! calibration parameter a for the percolation booster parameter
    type(grid_r),dimension(2)::b_perc           ! calibration parameter b for the percolation booster parameter
    type(grid_r)::h_meth                        ! irrigation volume [mm]
    type(grid_r)::cell_area                     ! area of the calculation cell (vectorialization)
    type(grid_r):: h_maxpond                    ! maximum ponding depth [mm]
    type(grid_i)::irr_starts                    ! doy of the year when irrigation period starts
    type(grid_i)::irr_ends                      ! doy of the year when irrigation period ends
    type(grid_i)::irandom                       ! a map with the number to use to shift crop growing
end type spatial_info

! Store the water content in mm
type vol_mm
    real(dp),dimension(:,:),pointer::h_fc
    real(dp),dimension(:,:),pointer::h_wp
    real(dp),dimension(:,:),pointer::h_sat
    real(dp),dimension(:,:),pointer::rew   ! only for the 1st evaporative layer
    real(dp),dimension(:,:),pointer::h_r
end type vol_mm

type wat_matrix
    type(vol_mm),dimension(2)::layer
    type(vol_mm),dimension(1)::theta2_rice
    real(dp),dimension(:,:),pointer::wat1_rew   ! soil water content at REW TODO: units?
    real(dp),dimension(:,:),pointer::few        ! fraction of soil exposed to evaporation
    real(dp),dimension(:,:),pointer::kc_max     ! maximum value of Kcb
end type wat_matrix

! Store the hydrological properties for paddy field
type soil2_rice
    integer::unit_soil_rice  ! unit to file that contains the parameters for rice
    real(dp)::k_sat_2=10.
    real(dp)::n_2
    real(dp)::theta2_FC
    real(dp)::theta2_R
    real(dp)::theta2_SAT
    real(dp)::theta2_WP
end type soil2_rice

end module
