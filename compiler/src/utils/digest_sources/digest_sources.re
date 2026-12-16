let () = {
  let files = List.tl(Array.to_list(Sys.argv));
  let digests = List.map(file => Digest.to_hex(Digest.file(file)), files);
  Printf.printf(
    "let digest = %S\n",
    Digest.to_hex(Digest.string(String.concat("", digests))),
  );
};
