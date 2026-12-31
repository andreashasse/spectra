-record(sp_error, {
    location :: [binary() | string() | atom() | integer()],
    type ::
        decode_error | type_mismatch | no_match | missing_data | not_matched_fields | unknown_field,
    ctx :: #{
        type => spectra:sp_type_or_ref() | spectra:map_field() | spectra:record_field(),
        value => dynamic(),
        errors => [{spectra:sp_type(), [#sp_error{}]}],
        message => binary(),
        allowed_values => [term()],
        type_args => [{atom(), spectra:sp_type()}],
        err_type => atom(),
        err_reason => term()
    }
}).
