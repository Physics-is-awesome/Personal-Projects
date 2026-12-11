!> Data output: diagnostics CSV, matrix snapshots, reconstructed fields, performance report.
!>
!> FILE FORMATS (full description in README.md, "Output files")
!>  diagnostics.csv       one row per diagnostic output; header names every column.
!>  snapshots.h5          (HDF5 build)  /snapshots/sNNNNNN/{W (N,N,2), eigenvalues (N)}; Python sees
!>                        data[i,j,0] + 1j*data[i,j,1] = W_ij.  Attributes on each group: step, time;
!>                        on the file: N, lmax, hbar, basis/normalisation strings.
!>  snapshots/ (no HDF5)  snapshot_NNNNNN.bin = raw little-endian complex128 (real,imag pairs),
!>                        COLUMN-MAJOR (Fortran order) N*N entries, plus snapshot_NNNNNN.meta (text);
!>                        numpy: np.fromfile(f, '<c16').reshape(N,N,order='F').   Nothing is discarded.
!>  fields.h5 / fields_NNNNNN.csv   omega and psi on the (theta,phi) grid.
!>  performance.toml      timers (inclusive) and per-step averages.
module data_output
  use precision
  use constants
  use timing
  use configuration
  use diagnostics
  use integrator_types
#ifdef ZEITLIN_HDF5
  use hdf5
  use h5lt
#endif
  implicit none
  private
  public :: hdf5_enabled, make_directory, csv_open, csv_write_row, csv_close
  public :: write_snapshot, write_fields, write_performance, write_text_index_header, append_text_index

  integer, public :: csv_unit = -1

contains

  logical function hdf5_enabled()
#ifdef ZEITLIN_HDF5
    hdf5_enabled = .true.
#else
    hdf5_enabled = .false.
#endif
  end function hdf5_enabled

  subroutine make_directory(path)
    character(len=*), intent(in) :: path
    integer :: stat
    call execute_command_line('mkdir -p "'//trim(path)//'"', exitstat=stat)
    if (stat /= 0) call cfg_fail('cannot create output directory: '//trim(path))
  end subroutine make_directory

  subroutine csv_open(filename, header)
    character(len=*), intent(in) :: filename, header
    integer :: ios
    open(newunit=csv_unit, file=filename, status='replace', action='write', iostat=ios)
    if (ios /= 0) call cfg_fail('cannot open diagnostics file: '//trim(filename))
    write(csv_unit,'(a)') trim(header)
  end subroutine csv_open

  subroutine csv_write_row(row)
    character(len=*), intent(in) :: row
    write(csv_unit,'(a)') trim(row)
    flush(csv_unit)
  end subroutine csv_write_row

  subroutine csv_close()
    if (csv_unit >= 0) close(csv_unit)
    csv_unit = -1
  end subroutine csv_close

  subroutine write_text_index_header(filename)
    character(len=*), intent(in) :: filename
    integer :: u
    open(newunit=u, file=filename, status='replace', action='write')
    write(u,'(a)') 'step,time,item'
    close(u)
  end subroutine write_text_index_header

  subroutine append_text_index(filename, step, time, item)
    character(len=*), intent(in) :: filename, item
    integer, intent(in) :: step
    real(wp), intent(in) :: time
    integer :: u
    open(newunit=u, file=filename, status='old', position='append', action='write')
    write(u,'(i0,a,es23.15e3,a,a)') step, ',', time, ',', trim(item)
    close(u)
  end subroutine append_text_index

  !> Store the complex matrix W (skew-Hermitian, in su(N)) and its eigenvalue spectrum.
  subroutine write_snapshot(dir, step, time, w, eig, hbar, lmax, first)
    character(len=*), intent(in) :: dir
    integer, intent(in) :: step, lmax
    real(wp), intent(in) :: time, hbar, eig(:)
    complex(wp), intent(in) :: w(:,:)
    logical, intent(in) :: first
    integer :: n
    character(len=16) :: tag
    n = size(w,1)
    write(tag,'(i6.6)') step
    call timer_start(T_OUTPUT)
#ifdef ZEITLIN_HDF5
    block
      integer(HID_T) :: fid, gid
      integer :: err
      integer(HSIZE_T) :: dims3(3), dims1(1)
      real(wp), allocatable :: buf(:,:,:)
      character(len=64) :: gname
      integer :: i, j
      call h5open_f(err)
      if (first) then
         call h5fcreate_f(trim(dir)//'/snapshots.h5', H5F_ACC_TRUNC_F, fid, err)
         call h5gcreate_f(fid, '/snapshots', gid, err); call h5gclose_f(gid, err)
         call h5ltset_attribute_int_f(fid, '/', 'N', [n], 1_SIZE_T, err)
         call h5ltset_attribute_int_f(fid, '/', 'lmax', [lmax], 1_SIZE_T, err)
         call h5ltset_attribute_double_f(fid, '/', 'hbar', [hbar], 1_SIZE_T, err)
         call h5ltset_attribute_string_f(fid, '/', 'description', &
              'Zeitlin vorticity matrix W in su(N); Omega=-iW Hermitian; W[i,j]=data[i,j,0]+1j*data[i,j,1]', err)
         call h5ltset_attribute_string_f(fid, '/', 'basis_convention', &
              'T_lm Condon-Shortley, (4pi/N)Tr(T_lm^dagger T_l''m'')=delta, Omega=sum omega_lm T_lm', err)
         call h5ltset_attribute_string_f(fid, '/', 'normalisation', &
              'omega=sum omega_lm Y_lm, int|Y_lm|^2=1 on unit sphere; dW/dt=(1/hbar)[Delta^-1 W,W]', err)
      else
         call h5fopen_f(trim(dir)//'/snapshots.h5', H5F_ACC_RDWR_F, fid, err)
      end if
      gname = '/snapshots/s'//trim(tag)
      call h5gcreate_f(fid, trim(gname), gid, err)
      call h5gclose_f(gid, err)
      allocate(buf(2,n,n))
      do j = 1, n
         do i = 1, n
            buf(1,j,i) = real(w(i,j), wp)       ! stored so that numpy sees data[i,j,:] = W_ij
            buf(2,j,i) = aimag(w(i,j))
         end do
      end do
      dims3 = [int(2,HSIZE_T), int(n,HSIZE_T), int(n,HSIZE_T)]
      call h5ltmake_dataset_double_f(fid, trim(gname)//'/W', 3, dims3, buf, err)
      dims1 = [int(size(eig),HSIZE_T)]
      call h5ltmake_dataset_double_f(fid, trim(gname)//'/eigenvalues', 1, dims1, eig, err)
      call h5ltset_attribute_double_f(fid, trim(gname), 'time', [time], 1_SIZE_T, err)
      call h5ltset_attribute_int_f(fid, trim(gname), 'step', [step], 1_SIZE_T, err)
      call h5fclose_f(fid, err)
      call h5close_f(err)
      if (err /= 0) call cfg_fail('HDF5 error while writing snapshot')
    end block
#else
    block
      integer :: u, i, j
      if (first) call make_directory(trim(dir)//'/snapshots')
      open(newunit=u, file=trim(dir)//'/snapshots/snapshot_'//trim(tag)//'.bin', status='replace', &
           access='stream', form='unformatted', action='write')
      write(u) ((w(i,j), i=1,n), j=1,n)                    ! complex128, column-major
      close(u)
      open(newunit=u, file=trim(dir)//'/snapshots/snapshot_'//trim(tag)//'.meta', status='replace', action='write')
      write(u,'(a,i0)') 'N = ', n
      write(u,'(a,i0)') 'lmax = ', lmax
      write(u,'(a,i0)') 'step = ', step
      write(u,'(a,es24.16)') 'time = ', time
      write(u,'(a,es24.16)') 'hbar = ', hbar
      write(u,'(a)') 'format = raw complex128 little-endian, column-major (Fortran order), N*N entries'
      write(u,'(a)') 'convention = W in su(N); Omega = -iW Hermitian; Omega = sum omega_lm T_lm; T_lm Condon-Shortley, (4pi/N)Tr(T^dag T)=delta'
      write(u,'(a)') 'eigenvalues of Omega (ascending):'
      write(u,'(es24.16)') (eig(i), i=1,size(eig))
      close(u)
    end block
#endif
    call timer_stop(T_OUTPUT)
  end subroutine write_snapshot

  !> omega, psi on the (theta,phi) grid; format = 'hdf5' | 'csv' | 'both'.
  subroutine write_fields(dir, fmt, step, time, theta, phi, omega, psi, first)
    character(len=*), intent(in) :: dir, fmt
    integer, intent(in) :: step
    real(wp), intent(in) :: time, theta(:), phi(:), omega(:,:), psi(:,:)
    logical, intent(in) :: first
    character(len=16) :: tag
    integer :: nt, np, i, j, u
    nt = size(theta); np = size(phi)
    write(tag,'(i6.6)') step
    call timer_start(T_OUTPUT)
    if (trim(fmt) == 'csv' .or. trim(fmt) == 'both' .or. (trim(fmt) == 'hdf5' .and. .not. hdf5_enabled())) then
       if (trim(fmt) == 'hdf5' .and. first) write(*,'(a)') 'NOTE: HDF5 not available in this build; writing fields as CSV instead.'
       open(newunit=u, file=trim(dir)//'/fields_'//trim(tag)//'.csv', status='replace', action='write')
       write(u,'(a,i0,a,es23.15e3)') '# step=', step, ' time=', time
       write(u,'(a)') '# theta = colatitude (rad), phi = longitude (rad); grid theta_i=(i-1/2)pi/ntheta, phi_j=2pi(j-1)/nphi'
       write(u,'(a)') 'theta,phi,omega,psi'
       do i = 1, nt
          do j = 1, np
             write(u,'(es23.15e3,3(a,es23.15e3))') theta(i), ',', phi(j), ',', omega(i,j), ',', psi(i,j)
          end do
       end do
       close(u)
    end if
#ifdef ZEITLIN_HDF5
    if (trim(fmt) == 'hdf5' .or. trim(fmt) == 'both') then
       block
         integer(HID_T) :: fid, gid
         integer :: err
         integer(HSIZE_T) :: dims2(2), dims1(1)
         real(wp), allocatable :: bo(:,:), bp(:,:)
         character(len=64) :: gname
         call h5open_f(err)
         if (first) then
            call h5fcreate_f(trim(dir)//'/fields.h5', H5F_ACC_TRUNC_F, fid, err)
            call h5gcreate_f(fid, '/fields', gid, err); call h5gclose_f(gid, err)
            dims1 = [int(nt,HSIZE_T)]
            call h5ltmake_dataset_double_f(fid, '/theta', 1, dims1, theta, err)
            dims1 = [int(np,HSIZE_T)]
            call h5ltmake_dataset_double_f(fid, '/phi', 1, dims1, phi, err)
            call h5ltset_attribute_string_f(fid, '/', 'description', &
                 'omega[i,j], psi[i,j] at colatitude theta[i], longitude phi[j]; unit sphere', err)
         else
            call h5fopen_f(trim(dir)//'/fields.h5', H5F_ACC_RDWR_F, fid, err)
         end if
         gname = '/fields/f'//trim(tag)
         call h5gcreate_f(fid, trim(gname), gid, err); call h5gclose_f(gid, err)
         allocate(bo(np,nt), bp(np,nt))
         bo = transpose(omega); bp = transpose(psi)       ! numpy then sees [i_theta, j_phi]
         dims2 = [int(np,HSIZE_T), int(nt,HSIZE_T)]
         call h5ltmake_dataset_double_f(fid, trim(gname)//'/omega', 2, dims2, bo, err)
         call h5ltmake_dataset_double_f(fid, trim(gname)//'/psi', 2, dims2, bp, err)
         call h5ltset_attribute_double_f(fid, trim(gname), 'time', [time], 1_SIZE_T, err)
         call h5ltset_attribute_int_f(fid, trim(gname), 'step', [step], 1_SIZE_T, err)
         call h5fclose_f(fid, err)
         call h5close_f(err)
       end block
    end if
#endif
    call timer_stop(T_OUTPUT)
  end subroutine write_fields

  subroutine write_performance(filename, nsteps, n)
    character(len=*), intent(in) :: filename
    integer, intent(in) :: nsteps, n
    integer :: u, k
    real(wp) :: tot
    tot = timer_elapsed(T_TOTAL)
    open(newunit=u, file=filename, status='replace', action='write')
    write(u,'(a)') '# Performance report. All timers are wall-clock seconds and INCLUSIVE:'
    write(u,'(a)') '#   integrator includes nonlinear_solve, commutator and laplacian time spent inside it;'
    write(u,'(a)') '#   nonlinear_solve includes linear_algebra (LU factor/solve) and laplacian solves.'
    write(u,'(a)') '#   Do not sum the categories.  Calls count completed start/stop intervals.'
    write(u,'(a)') '[run]'
    write(u,'(a,i0)') 'matrix_dimension = ', n
    write(u,'(a,i0)') 'steps = ', nsteps
    write(u,'(a,es15.7)') 'total_runtime_s = ', tot
    if (nsteps > 0) write(u,'(a,es15.7)') 'mean_wall_per_step_s = ', timer_elapsed(T_INTEGRATOR)/real(nsteps, wp)
    write(u,'(a)') ''
    write(u,'(a)') '[timers]'
    do k = 1, N_TIMERS
       write(u,'(a,a,es15.7)') trim(timer_names(k)), '_s = ', timer_elapsed(k)
       write(u,'(a,a,i0)') trim(timer_names(k)), '_calls = ', timer_calls(k)
       if (tot > 0.0_wp) write(u,'(a,a,f9.4)') trim(timer_names(k)), '_fraction_of_total = ', timer_elapsed(k)/tot
    end do
    close(u)
  end subroutine write_performance
end module data_output
