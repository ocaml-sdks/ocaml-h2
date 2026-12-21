(*----------------------------------------------------------------------------
 *  Copyright (c) 2019 António Nuno Monteiro
 *
 *  All rights reserved.
 *
 *  Redistribution and use in source and binary forms, with or without
 *  modification, are permitted provided that the following conditions are met:
 *
 *  1. Redistributions of source code must retain the above copyright notice,
 *  this list of conditions and the following disclaimer.
 *
 *  2. Redistributions in binary form must reproduce the above copyright
 *  notice, this list of conditions and the following disclaimer in the
 *  documentation and/or other materials provided with the distribution.
 *
 *  3. Neither the name of the copyright holder nor the names of its
 *  contributors may be used to endorse or promote products derived from this
 *  software without specific prior written permission.
 *
 *  THIS SOFTWARE IS PROVIDED BY THE COPYRIGHT HOLDERS AND CONTRIBUTORS "AS IS"
 *  AND ANY EXPRESS OR IMPLIED WARRANTIES, INCLUDING, BUT NOT LIMITED TO, THE
 *  IMPLIED WARRANTIES OF MERCHANTABILITY AND FITNESS FOR A PARTICULAR PURPOSE
 *  ARE DISCLAIMED. IN NO EVENT SHALL THE COPYRIGHT HOLDER OR CONTRIBUTORS BE
 *  LIABLE FOR ANY DIRECT, INDIRECT, INCIDENTAL, SPECIAL, EXEMPLARY, OR
 *  CONSEQUENTIAL DAMAGES (INCLUDING, BUT NOT LIMITED TO, PROCUREMENT OF
 *  SUBSTITUTE GOODS OR SERVICES; LOSS OF USE, DATA, OR PROFITS; OR BUSINESS
 *  INTERRUPTION) HOWEVER CAUSED AND ON ANY THEORY OF LIABILITY, WHETHER IN
 *  CONTRACT, STRICT LIABILITY, OR TORT (INCLUDING NEGLIGENCE OR OTHERWISE)
 *  ARISING IN ANY WAY OUT OF THE USE OF THIS SOFTWARE, EVEN IF ADVISED OF THE
 *  POSSIBILITY OF SUCH DAMAGE.
 *---------------------------------------------------------------------------*)

type header =
  { name : string
  ; value : string
    (* From RFC7541§7.1.3:
     *   Implementations can also choose to protect sensitive header fields
     *   by not compressing them and instead encoding their value as
     *   literals. *)
  ; sensitive : bool
  }

type error =
  | Decoding_error
  | Header_list_too_large
  (** The headers take more than the decoder's [max_header_list_size]. The
          block was decoded to its end, so that the dynamic table is that of
          the encoder: the decoder can go on with the next block. *)

module Encoder : sig
  type t

  val create : int -> t
  (** [create capacity] initializes an encoder with a dynamic table with maximum
      size [capacity], or 4,096 bytes if that is smaller. This size is an
      approximation of the memory overhead in bytes.

      See {{:https://tools.ietf.org/html/rfc7541#section-4.1} RFC7541§4.1} for
      more details. *)

  val encode_header : t -> Faraday.t -> header -> unit
  (** [encode_header encoder f header] writes an encoded header to the Faraday
      buffer [f]. *)

  val set_capacity : t -> int -> unit
  (** [set_capacity encoder capacity] sets the maximum size that the decoder
      allows for [encoder]'s dynamic table, as SETTINGS_HEADER_TABLE_SIZE
      gives it. The encoder uses at most 4,096 bytes, HTTP/2's initial size,
      and tells the decoder of a change at the start of the next header
      block (see {!start_block}).

      See {{:https://tools.ietf.org/html/rfc7540#section-6.5.2} RFC7540§6.5.2}
      and {{:https://tools.ietf.org/html/rfc7541#section-4.2} RFC7541§4.2} for
      more details. *)

  val start_block : t -> Faraday.t -> unit
  (** [start_block encoder f] starts a header block: it writes the dynamic
      table size updates that a change of size since the last block needs,
      if any. Call it before the block's first {!encode_header}.

      See {{:https://tools.ietf.org/html/rfc7541#section-4.2} RFC7541§4.2}. *)
end

module Decoder : sig
  type t

  val create : ?max_header_list_size:int -> int -> t
  (** [create ?max_header_list_size capacity] initializes a decoder with a
      dynamic table with maximum size [capacity]. This size is an approximation
      of the memory usage in bytes.

      A header block whose headers take more than [max_header_list_size] bytes
      fails with [Header_list_too_large]; without it, there is no limit. The
      size is that of SETTINGS_MAX_HEADER_LIST_SIZE (RFC7540§6.5.2): the sum,
      for each header, of the lengths of its name and value, uncompressed, plus
      32 bytes. A block can hold much more than its own size, since one byte
      can stand for a header of the dynamic table; the headers past the limit
      are not kept.

      See {{:https://tools.ietf.org/html/rfc7541#section-4.1} RFC7541§4.1} for
      more details. *)

  val set_capacity : t -> int -> (unit, error) result
  (** [set_capacity decoder capacity] sets [decoder]'s dynamic table size to
      maximum size [capacity]. This size is an approximation of the memory
      overhead in bytes.

      See {{:https://tools.ietf.org/html/rfc7540#section-6.5.2} RFC7540§6.5.2}
      and {{:https://tools.ietf.org/html/rfc7541#section-4.1} RFC7541§4.1} for
      more details. *)

  val decode_headers : t -> (header list, error) result Angstrom.t
  (** [decode_headers decoder] creates an Angstrom parser that will decode a
      header block and return a list of the decoded headers *)

  val decode_headers_bigstring :
     t
    -> ?off:int
    -> ?len:int
    -> Bigstringaf.t
    -> (header list, error) result
  (** [decode_headers_bigstring decoder ?off ?len buf] directly decodes a
      complete HPACK header block from [buf] without going through Angstrom,
      returning the decoded headers in reverse order (matching
      {!decode_headers}). *)
end
