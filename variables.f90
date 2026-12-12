module variables
	implicit none
    integer, parameter :: dp = kind(1.0d0)
    integer :: M, k_maxit, iter
    real(dp) :: sigma, sigm1, tol, ne0
    real(dp), allocatable :: r_k(:), r_half_k(:), h_k(:), h_half_k(:)
    real(dp) :: D_e, D_i, k_e, k_i, N, beta_ei, rho
    real(dp), parameter :: p = 1.0e5_dp
    !real(dp), parameter :: gamm = 0.01_dp
    real(dp), parameter :: j_b = 1.0e-3_dp, E_b = 110.0_dp
    real(dp), parameter :: rho_f = 2712.0_dp, z_f = 1.4e-6_dp
    real(dp), parameter :: T_gas = 300.0_dp
    real(dp), parameter :: mu = 3.995e-2_dp
    real(dp), parameter :: m_e = 9.1e-31_dp
    real(dp), parameter :: k_b = 1.380649e-23_dp, pi = 3.14159265_dp
    real(dp), parameter :: e = 1.602176634e-19_dp, epsilon0 = 8.85e-12_dp
    real(dp) :: I_circ, V_bat, V_plasm, R !ток в схеме, напряжение источника, напряжение между обкладками, сопротивление резистора
    real(dp) :: L, S !расстояние между пластинами и их площадь 
    real(dp) :: v_e, v_i, T_e
    real(dp), parameter :: E_ion = 15.76_dp * e
    real(dp), allocatable :: q_ion(:)
    real(dp), allocatable :: n_e_i(:), n_i_i(:), E_r_i(:)
    real(dp), allocatable :: n_e_final(:), n_i_final(:), E_r_final(:), phi(:)
    real(dp), allocatable :: j_tot(:), j_e(:), j_i(:)
    character ch    
    character*6 ch_nt0
end module variables
