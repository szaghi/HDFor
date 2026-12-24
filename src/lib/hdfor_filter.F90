!< HDFor, the filters of chunks.
module hdfor_filter
!< HDFor, the filters of chunks (HDF5 File Format Specification 3.0, section IV.A.2.l).
!<
!< A chunk goes through the filters in their order when it is written, and back when it is read. Its mask tells which ones were
!< left out for it.
use hdfor_bytes, only : byte_cursor, byte_writer, to_i1p
use hdfor_checksum, only : fletcher32
use hdfor_error, only : hdf5_error, text_of, HDF5_ERROR_CHECKSUM, HDF5_ERROR_FORMAT, HDF5_ERROR_UNSUPPORTED
use hdfor_filter_bits, only : nbit_decode, nbit_encode, scaleoffset_decode, scaleoffset_encode
use hdfor_lzf, only : lzf_decompress
use hdfor_szip, only : szip_decompress
use hdfor_zlib, only : zlib_compress, zlib_decompress
use hdfor_zstd, only : zstd_decompress
use penf, only : I1P, I4P, I8P
implicit none
private
public :: apply_filters
public :: decode_filters
public :: encode_filters
public :: filter_pipeline
public :: undo_filters

integer(I4P), parameter :: DEFLATE     = 1_I4P  !< Number of the filter that compresses.
integer(I4P), parameter :: SHUFFLE     = 2_I4P  !< Number of the filter that gathers the bytes of the same weight.
integer(I4P), parameter :: FLETCHER    = 3_I4P  !< Number of the filter that adds a checksum.
integer(I4P), parameter :: SZIP        = 4_I4P  !< szip: Adaptive Entropy Coding (read).
integer(I4P), parameter :: NBIT        = 5_I4P  !< n-bit: the bits of the precision of each element.
integer(I4P), parameter :: SCALEOFFSET = 6_I4P  !< Scale-offset: each element less the least, in as few bits as they need.
integer(I4P), parameter :: LZF         = 32000_I4P !< LZF, of h5py and PyTables (read).
integer(I4P), parameter :: ZSTD        = 32015_I4P !< Zstandard, of hdf5plugin (read).
integer(I4P), parameter :: PARAMS_MAX  = 24_I4P !< Parameters kept of a filter: those of scale-offset (20) and of n-bit for
                                                !< an atomic datatype (8) fit.
integer(I4P), parameter :: FILTERS_MAX = 32_I4P !< Most filters of a chunk: the bits of a mask.
integer(I8P), parameter :: RATIO_MAX   = 1040_I8P !< Most bytes that a byte of a deflate stream can stand for (1032), and some.

type :: filter_pipeline
   !< The filters of a dataset.
   integer(I4P) :: n = 0_I4P                   !< How many.
   integer(I4P) :: id(FILTERS_MAX) = 0_I4P     !< Their numbers, in the order of writing.
   integer(I8P) :: value(FILTERS_MAX) = 0_I8P  !< The first parameter of each.
   integer(I4P) :: n_params(FILTERS_MAX) = 0_I4P !< Parameters of each.
   integer(I8P) :: params(PARAMS_MAX, FILTERS_MAX) = 0_I8P !< Them: the first PARAMS_MAX.
   integer(I8P) :: needed = 0_I8P              !< Those no chunk may go without, by bits.
endtype filter_pipeline
contains
   subroutine decode_filters(c, filters, error)
   !< Decode a filter message.
   type(byte_cursor),     intent(inout) :: c       !< Reader of the message.
   type(filter_pipeline), intent(out)   :: filters !< The filters.
   type(hdf5_error),      intent(inout) :: error   !< The error.
   integer(I8P)                         :: version !< Version of the message.
   integer(I8P)                         :: id      !< Number of a filter.
   integer(I8P)                         :: name    !< Bytes of its name.
   integer(I8P)                         :: values  !< Its parameters.
   integer(I4P)                         :: i       !< Counter.
   integer(I8P)                         :: k       !< Counter.

   version = c%get(1)
   filters%n = int(c%get(1), I4P)
   if (version == 1_I8P) call c%skip(6_I8P)
   if (version < 1_I8P .or. version > 2_I8P .or. filters%n > FILTERS_MAX) c%short = .true.
   do i = 1_I4P, filters%n
      if (c%short) exit
      id = c%get(2)
      name = 0_I8P
      if (version == 1_I8P .or. id >= 256_I8P) name = c%get(2)
      if (.not.btest(c%get(2), 0)) filters%needed = ibset(filters%needed, i - 1_I4P)
      values = c%get(2)
      if (version == 1_I8P) name = (name + 7_I8P) / 8_I8P * 8_I8P
      call c%skip(name)
      filters%id(i) = int(id, I4P)
      filters%n_params(i) = int(min(values, 1000000_I8P), I4P)
      do k = 1_I8P, values
         if (c%short) exit
         if (k <= int(PARAMS_MAX, I8P)) then
            filters%params(k,i) = c%get(4)
         else
            call c%skip(4_I8P)
         endif
      enddo
      filters%value(i) = filters%params(1,i)
      if (version == 1_I8P .and. mod(values, 2_I8P) == 1_I8P) call c%skip(4_I8P)
   enddo
   if (c%short) then
      call error%set(HDF5_ERROR_FORMAT, 'damaged file: the filters of a dataset', c%address)
      return
   endif
   do i = 1_I4P, filters%n
      if (all(filters%id(i) /= [DEFLATE, SHUFFLE, FLETCHER, SZIP, NBIT, SCALEOFFSET, LZF, ZSTD])) then
         call error%set(HDF5_ERROR_UNSUPPORTED, 'a dataset with the filter '//name_of(filters%id(i)), c%address)
      elseif (filters%id(i) == NBIT .and. filters%n_params(i) > 0_I4P .and. &
              (filters%n_params(i) /= 8_I4P .or. filters%params(min(4_I4P, PARAMS_MAX),i) /= 1_I8P) .and. &
              filters%params(min(2_I4P, PARAMS_MAX),i) == 0_I8P) then
         call error%set(HDF5_ERROR_UNSUPPORTED, 'a dataset with the filter nbit of a datatype not atomic', c%address)
      elseif (filters%id(i) == SCALEOFFSET .and. (filters%n_params(i) /= 20_I4P .or. filters%params(1,i) == 1_I8P)) then
         call error%set(HDF5_ERROR_UNSUPPORTED, 'a dataset with the filter scaleoffset not as the library writes it', &
                        c%address)
      endif
   enddo
   endsubroutine decode_filters

   pure function name_of(id) result(name)
   !< Return the name of a filter that HDFor does not have.
   integer(I4P), intent(in)  :: id   !< Its number.
   character(:), allocatable :: name !< Its name.

   select case(id)
   case(4_I4P)
      name = 'szip'
   case(5_I4P)
      name = 'nbit'
   case(6_I4P)
      name = 'scaleoffset'
   case(32000_I4P)
      name = 'LZF'
   case(32001_I4P)
      name = 'Blosc'
   case(32004_I4P)
      name = 'LZ4'
   case(32008_I4P)
      name = 'bitshuffle'
   case(32015_I4P)
      name = 'zstd'
   case default
      name = 'of number '//text_of(int(id, I8P))
   endselect
   endfunction name_of

   subroutine encode_filters(w, element, level, bits, value, elements, is_real, is_unsigned)
   !< Append the filter message of the datasets HDFor filters: shuffle, deflate, Fletcher-32; with `bits` (n-bit or
   !< scale-offset, szaghi/HDFor#4 6.4), that filter, then deflate if `level` > 0, then Fletcher-32. Each but Fletcher-32 may be
   !< left out of a chunk it does not shrink.
   type(byte_writer), intent(inout)        :: w           !< The message.
   integer(I8P),      intent(in)           :: element     !< Bytes of an element.
   integer(I4P),      intent(in)           :: level       !< Level of compression.
   integer(I4P),      intent(in), optional :: bits        !< NBIT or SCALEOFFSET; none if absent or 0.
   integer(I4P),      intent(in), optional :: value       !< Of n-bit, the bits kept; of scale-offset, the decimal digits of
                                                          !< reals, the bits of integers (0: as many as they need).
   integer(I8P),      intent(in), optional :: elements    !< Elements of a chunk.
   logical,           intent(in), optional :: is_real     !< Reals, else integers.
   logical,           intent(in), optional :: is_unsigned !< Unsigned integers.
   integer(I4P)                            :: bits_       !< The filter of the bits, local var.
   integer(I4P)                            :: k           !< Counter.

   bits_ = 0_I4P
   if (present(bits)) bits_ = bits
   call w%put(2_I8P, 1)                   ! version
   if (bits_ == 0_I4P) then
      call w%put(3_I8P, 1)                ! filters
      call w%put(int(SHUFFLE, I8P), 2)
      call w%put(1_I8P, 2)                ! a chunk may go without it
      call w%put(1_I8P, 2)                ! parameters
      call w%put(element, 4)
   else
      call w%put(merge(3_I8P, 2_I8P, level > 0_I4P), 1)
      call w%put(int(bits_, I8P), 2)
      call w%put(1_I8P, 2)                ! a chunk may go without it
      if (bits_ == NBIT) then             ! the parameters the library computes: their count, nothing to do (0), the
         call w%put(8_I8P, 2)             ! elements of a chunk, atomic (1), the size, little-endian (0), precision, offset
         call w%put(8_I8P, 4)
         call w%put(0_I8P, 4)
         call w%put(elements, 4)
         call w%put(1_I8P, 4)
         call w%put(element, 4)
         call w%put(0_I8P, 4)
         call w%put(int(value, I8P), 4)
         call w%put(0_I8P, 4)
      else                                ! scale-offset: the scale type (0, reals by decimal digits; 2, integers), the factor,
         call w%put(20_I8P, 2)            ! the elements, the class, the size, the sign, the order, no fill value, 12 zeros
         call w%put(merge(0_I8P, 2_I8P, is_real), 4)
         call w%put(int(value, I8P), 4)
         call w%put(elements, 4)
         call w%put(merge(1_I8P, 0_I8P, is_real), 4)
         call w%put(element, 4)
         call w%put(merge(0_I8P, 1_I8P, is_unsigned .and. .not.is_real), 4)
         call w%put(0_I8P, 4)
         call w%put(0_I8P, 4)
         do k = 1_I4P, 12_I4P
            call w%put(0_I8P, 4)
         enddo
      endif
      if (level == 0_I4P) then
         call w%put(int(FLETCHER, I8P), 2)
         call w%put(0_I8P, 2)
         call w%put(0_I8P, 2)
         return
      endif
   endif
   call w%put(int(DEFLATE, I8P), 2)
   call w%put(1_I8P, 2)
   call w%put(1_I8P, 2)
   call w%put(int(level, I8P), 4)
   call w%put(int(FLETCHER, I8P), 2)
   call w%put(0_I8P, 2)                   ! no chunk goes without it
   call w%put(0_I8P, 2)
   endsubroutine encode_filters

   subroutine undo_filters(filters, mask, bytes, n, wanted, position, error)
   !< Take a chunk back through its filters.
   type(filter_pipeline),     intent(in)    :: filters  !< The filters.
   integer(I8P),              intent(in)    :: mask     !< Those left out for this chunk, by bits.
   integer(I1P), allocatable, intent(inout) :: bytes(:) !< The chunk, as in the file; then its data.
   integer(I8P),              intent(inout) :: n        !< Its bytes.
   integer(I8P),              intent(in)    :: wanted   !< Bytes of the data.
   integer(I8P),              intent(in)    :: position !< Address of the chunk.
   type(hdf5_error),          intent(inout) :: error    !< The error.
   integer(I1P), allocatable                :: other(:) !< The chunk after a filter.
   integer(I8P)                             :: m        !< Its bytes.
   integer(I4P)                             :: i        !< Counter.
   logical                                  :: is_right !< The filter found nothing wrong.

   if (iand(mask, filters%needed) /= 0_I8P) then
      call error%set(HDF5_ERROR_FORMAT, 'damaged file: a chunk without a filter that it must have', position)
      return
   endif
   do i = filters%n, 1_I4P, -1_I4P
      if (btest(mask, i - 1_I4P)) cycle
      select case(filters%id(i))
      case(FLETCHER)
         if (n < 4_I8P) then
            is_right = .false.
         else
            is_right = has_checksum(bytes, n)
            n = n - 4_I8P
         endif
         if (.not.is_right) then
            call error%set(HDF5_ERROR_CHECKSUM, 'damaged file: the checksum of a chunk does not match', position)
            return
         endif
      case(DEFLATE)
         is_right = wanted / RATIO_MAX <= n ! or no stream of these bytes holds so many
         if (is_right) then
            allocate(other(wanted + 4_I8P * filters%n)) ! a checksum may have been added before
            call zlib_decompress(bytes(1:n), other, m, is_right)
         endif
         if (.not.is_right) then
            call error%set(HDF5_ERROR_FORMAT, 'damaged file: a chunk cannot be decompressed', position)
            return
         endif
         call move_alloc(from=other, to=bytes)
         n = m
      case(SHUFFLE)
         allocate(other(n))
         call gather(bytes, n, filters%value(i), other, .false.)
         call move_alloc(from=other, to=bytes)
      case(LZF)
         allocate(other(wanted + 4_I8P * filters%n)) ! as deflate: a checksum may have been added before
         call lzf_decompress(bytes(1:n), other, m, is_right)
         if (.not.is_right) then
            call error%set(HDF5_ERROR_FORMAT, 'damaged file: a chunk cannot be decompressed (LZF)', position)
            return
         endif
         call move_alloc(from=other, to=bytes)
         n = m
      case(ZSTD)
         allocate(other(wanted + 4_I8P * filters%n))
         call zstd_decompress(bytes(1:n), other, m, is_right)
         if (.not.is_right) then
            call error%set(HDF5_ERROR_FORMAT, 'damaged file: a chunk cannot be decompressed (zstd)', position)
            return
         endif
         call move_alloc(from=other, to=bytes)
         n = m
      case(SZIP)
         call szip_decompress(filters%params(:,i), filters%n_params(i), bytes(1:n), wanted + 4_I8P * filters%n, other, m, &
                              is_right)
         if (is_right) is_right = m <= wanted + 4_I8P * filters%n
         if (.not.is_right) then
            call error%set(HDF5_ERROR_FORMAT, 'damaged file: a chunk cannot be decompressed (szip)', position)
            return
         endif
         call move_alloc(from=other, to=bytes)
         n = m
      case(NBIT)
         call nbit_decode(filters%params(:,i), filters%n_params(i), bytes(1:n), wanted + 4_I8P * filters%n, other, m, is_right)
         if (is_right) is_right = m <= wanted + 4_I8P * filters%n
         if (.not.is_right) then
            call error%set(HDF5_ERROR_FORMAT, 'damaged file: a chunk cannot be unpacked (nbit)', position)
            return
         endif
         call move_alloc(from=other, to=bytes)
         n = m
      case(SCALEOFFSET)
         call scaleoffset_decode(filters%params(:,i), filters%n_params(i), bytes(1:n), wanted + 4_I8P * filters%n, other, m, &
                                 is_right)
         if (is_right) is_right = m <= wanted + 4_I8P * filters%n
         if (.not.is_right) then
            call error%set(HDF5_ERROR_FORMAT, 'damaged file: a chunk cannot be unpacked (scaleoffset)', position)
            return
         endif
         call move_alloc(from=other, to=bytes)
         n = m
      endselect
   enddo
   if (n /= wanted) call error%set(HDF5_ERROR_FORMAT, 'damaged file: a chunk of '//text_of(n)//' bytes, not '// &
                                   text_of(wanted), position)
   endsubroutine undo_filters

   pure function has_checksum(bytes, n)
   !< Return true if the last 4 bytes are the checksum of the others.
   integer(I8P), intent(in) :: n            !< Number of bytes.
   integer(I1P), intent(in) :: bytes(n)     !< The bytes.
   logical                  :: has_checksum !< The checksum matches.
   integer(I8P)             :: stored       !< The checksum stored.
   integer(I8P)             :: right        !< The right one.
   integer(I4P)             :: i            !< Counter.

   stored = 0_I8P
   do i = 0_I4P, 3_I4P
      stored = 256_I8P * stored + iand(int(bytes(n-i), I8P), 255_I8P)
   enddo
   right = fletcher32(bytes, n - 4_I8P)
   ! the library before 1.6.3 swapped the bytes of each half on little-endian machines, and reads both
   has_checksum = stored == right .or. stored == ior(ishft(iand(right, 16711935_I8P), 8), &
                                                    iand(ishft(right, -8), 16711935_I8P))
   endfunction has_checksum

   pure subroutine gather(bytes, n, element, other, is_gathered)
   !< Gather the bytes of the same weight of the elements (`is_gathered`), or put them back.
   integer(I8P), intent(in)    :: n           !< Number of bytes.
   integer(I1P), intent(in)    :: bytes(n)    !< The bytes.
   integer(I8P), intent(in)    :: element     !< Bytes of an element.
   integer(I1P), intent(inout) :: other(n)    !< The bytes in the other order.
   logical,      intent(in)    :: is_gathered !< The other order is the gathered one.
   integer(I8P)                :: elements    !< Number of elements.
   integer(I8P)                :: i, j        !< Counters.

   if (element <= 1_I8P .or. element > n) then
      other = bytes
      return
   endif
   elements = n / element
   if (is_gathered) then
      do j = 1_I8P, element
         do i = 1_I8P, elements
            other((j-1)*elements+i) = bytes((i-1)*element+j)
         enddo
      enddo
   else
      do j = 1_I8P, element
         do i = 1_I8P, elements
            other((i-1)*element+j) = bytes((j-1)*elements+i)
         enddo
      enddo
   endif
   other(elements*element+1:n) = bytes(elements*element+1:n) ! what is left of an element stays at the end
   endsubroutine gather

   subroutine apply_filters(bytes, n, element, level, packed, m, mask, bits, value, is_real, is_unsigned)
   !< Take a chunk through shuffle, deflate and Fletcher-32 (one that does not shrink goes without the first two); with `bits`,
   !< through n-bit or scale-offset, then deflate if `level` > 0, then Fletcher-32, each but the last left out of a chunk that
   !< it does not shrink.
   integer(I8P),                     intent(in)    :: n         !< Bytes of the chunk.
   integer(I1P),                     intent(in)    :: bytes(n)  !< Its data.
   integer(I8P),                     intent(in)    :: element   !< Bytes of an element.
   integer(I4P),                     intent(in)    :: level     !< Level of compression.
   integer(I1P), target, contiguous, intent(inout) :: packed(:) !< The chunk as it goes to the file: room for `n` + 4 bytes.
   integer(I8P),                     intent(out)   :: m         !< Its bytes.
   integer(I8P),                     intent(out)   :: mask      !< The filters left out, by bits.
   integer(I4P),           optional, intent(in)    :: bits      !< NBIT or SCALEOFFSET; none if absent or 0.
   integer(I4P),           optional, intent(in)    :: value     !< Its parameter (`encode_filters`).
   logical,                optional, intent(in)    :: is_real   !< Reals, else integers.
   logical,                optional, intent(in)    :: is_unsigned !< Unsigned integers.
   integer(I1P), allocatable, target               :: other(:)  !< The data, shuffled, or their bits packed.
   integer(I8P)                                    :: checksum  !< Fletcher-32 of the chunk.
   integer(I8P)                                    :: o         !< Bytes of the bits packed.
   integer(I4P)                                    :: bits_     !< The filter of the bits, local var.
   integer(I4P)                                    :: i         !< Counter.

   bits_ = 0_I4P
   if (present(bits)) bits_ = bits
   mask = 0_I8P
   if (bits_ == 0_I4P) then
      allocate(other(n))
      call gather(bytes, n, element, other, .true.)
      call zlib_compress(other, level, packed(1:n-1), m)
      if (m == 0_I8P) then
         mask = 3_I8P
         m = n
         packed(1:n) = bytes
      endif
   else
      if (bits_ == NBIT) then
         call nbit_encode(element, .false., int(value, I8P), 0_I8P, bytes, other, o)
      else
         call scaleoffset_encode(element, .false., is_real, is_unsigned, value, bytes, other, o)
      endif
      if (o >= n) then ! it does not shrink the chunk: left out of it
         mask = 1_I8P
         deallocate(other)
         allocate(other(n))
         other = bytes
         o = n
      endif
      m = 0_I8P
      if (level > 0_I4P) call zlib_compress(other(1:o), level, packed(1:o-1), m)
      if (m == 0_I8P) then ! deflate, if asked, does not shrink it either
         if (level > 0_I4P) mask = ior(mask, 2_I8P)
         m = o
         packed(1:o) = other(1:o)
      endif
   endif
   checksum = fletcher32(packed, m)
   do i = 0_I4P, 3_I4P
      packed(m+1+i) = to_i1p(ibits(checksum, 8_I4P * i, 8_I4P))
   enddo
   m = m + 4_I8P
   endsubroutine apply_filters
endmodule hdfor_filter
