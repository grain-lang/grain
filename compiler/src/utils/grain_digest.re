open Sexplib.Conv;

/* See: https://github.com/janestreet/ppx_sexp_conv/issues/26 */
type digest = Digest.t;
let digest_of_sexp = d =>
  try(Digest.from_hex(Sexplib.Conv.string_of_sexp(d))) {
  | Invalid_argument(_) => of_sexp_error("digest_of_sexp: Invalid Digest", d)
  };
let sexp_of_digest = d => Sexplib.Conv.sexp_of_string(Digest.to_hex(d));
let digest_to_yojson = d => `String(Digest.to_hex(d));
let digest_of_yojson =
  fun
  | `String(s) as d =>
    try(Result.Ok(Digest.from_hex(s))) {
    | Invalid_argument(_) =>
      Result.Error(
        "digest_of_yojson: Invalid Digest: " ++ Yojson.Safe.to_string(d),
      )
    }
  | d =>
    Result.Error(
      "digest_of_yojson: Invalid Digest: " ++ Yojson.Safe.to_string(d),
    );
