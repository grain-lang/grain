let rec copy_ascii =
        (source, source_index, buffer, buffer_index, limit, copied) =>
  if (copied == limit) {
    copied;
  } else {
    let byte = Char.code(String.unsafe_get(source, source_index + copied));
    if (byte >= 0x80) {
      copied;
    } else {
      buffer[buffer_index + copied] = Uchar.unsafe_of_int(byte);
      copy_ascii(
        source,
        source_index,
        buffer,
        buffer_index,
        limit,
        copied + 1,
      );
    };
  };

// cheaper than Sedlexing.Utf8's lexbufs, which decode through closures per character
let from_lazy_string = source => {
  let offset = ref(0);
  Sedlexing.create(
    ~bytes_per_char=Uchar.utf_8_byte_length,
    (buffer, position, count) => {
      let source = Lazy.force(source);
      let length = String.length(source);
      let rec fill = decoded_count => {
        let ascii_count =
          copy_ascii(
            source,
            offset^,
            buffer,
            position + decoded_count,
            min(count - decoded_count, length - offset^),
            0,
          );
        offset := offset^ + ascii_count;
        let decoded_count = decoded_count + ascii_count;
        if (decoded_count == count || offset^ == length) {
          decoded_count;
        } else {
          let decoded = String.get_utf_8_uchar(source, offset^);
          if (Uchar.utf_decode_is_valid(decoded)) {
            buffer[position + decoded_count] =
              Uchar.utf_decode_uchar(decoded);
            offset := offset^ + Uchar.utf_decode_length(decoded);
            fill(decoded_count + 1);
          } else if (decoded_count == 0) {
            raise(Sedlexing.MalFormed);
          } else {
            decoded_count;
          };
        };
      };
      fill(0);
    },
  );
};

let from_string = source => from_lazy_string(Lazy.from_val(source));

let from_channel = channel =>
  from_lazy_string(lazy(In_channel.input_all(channel)));
