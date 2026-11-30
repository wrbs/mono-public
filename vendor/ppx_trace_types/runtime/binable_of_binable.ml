open Core

let create (type a) (bin_t : _ Bin_prot.Type_class.t) ~to_binable ~of_binable
  : (module Binable.S with type t = a)
  =
  (* Inlined from [Binable.Of_binable_without_uuid]; we can't call the functor directly
     because we want this function to be portable and the compiler does not currently
     support portable functors.
  *)
  (module struct
    type t = a

    let bin_shape_t = bin_t.shape
    let bin_size_t a = bin_t.writer.size (to_binable a)
    let bin_write_t buf ~pos a = bin_t.writer.write buf ~pos (to_binable a)
    let bin_read_t buf ~pos_ref = of_binable (bin_t.reader.read buf ~pos_ref)
    let __bin_read_t__ buf ~pos_ref i = of_binable (bin_t.reader.vtag_read buf ~pos_ref i)
    let bin_writer_t : _ Bin_prot.Writer.t = { size = bin_size_t; write = bin_write_t }

    let bin_reader_t : _ Bin_prot.Reader.t =
      { read = bin_read_t; vtag_read = __bin_read_t__ }
    ;;

    let bin_t : _ Bin_prot.Type_class.t =
      { shape = bin_shape_t; writer = bin_writer_t; reader = bin_reader_t }
    ;;
  end)
;;
