-module(fail_max_native_record_fields).

-if(?OTP_RELEASE >= 29).

-export_record([r1, r2, r3, r5, r25, r26]).

-record #r1{one :: field}.

-record #r2{one :: field, two :: fields}.

-record #r3{one :: field, two :: fields, three = fields :: fields}.

-record #r5{f1, f2, f3, f4, f5}.

-record #r25{
    f01,
    f02,
    f03,
    f04,
    f05,
    f06,
    f07,
    f08,
    f09,
    f10,
    f11,
    f12,
    f13,
    f14,
    f15,
    f16,
    f17,
    f18,
    f19,
    f20,
    f21,
    f22,
    f23,
    f24,
    f25
}.

-record #r26{
    f01,
    f02,
    f03,
    f04,
    f05,
    f06,
    f07,
    f08,
    f09,
    f10,
    f11,
    f12,
    f13,
    f14,
    f15,
    f16,
    f17,
    f18,
    f19,
    f20,
    f21,
    f22,
    f23,
    f24,
    f25,
    f26
}.

%% Tuple records are checked by max_record_fields.
-record(tuple_record, {f1, f2, f3, f4, f5, f6, f7}).

-export([tuple_record/0]).

tuple_record() -> #tuple_record{}.

-endif.
