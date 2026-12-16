%%
%% %CopyrightBegin%
%%
%% SPDX-License-Identifier: Apache-2.0
%%
%% Copyright Ericsson AB 2015-2026. All Rights Reserved.
%%
%% Licensed under the Apache License, Version 2.0 (the "License");
%% you may not use this file except in compliance with the License.
%% You may obtain a copy of the License at
%%
%%     http://www.apache.org/licenses/LICENSE-2.0
%%
%% Unless required by applicable law or agreed to in writing, software
%% distributed under the License is distributed on an "AS IS" BASIS,
%% WITHOUT WARRANTIES OR CONDITIONS OF ANY KIND, either express or implied.
%% See the License for the specific language governing permissions and
%% limitations under the License.
%%
%% %CopyrightEnd%
%%
%%

-module(ssl_eqc_SUITE).

-behaviour(ct_suite).

%% Common test
-export([all/0,
         init_per_suite/1,
         init_per_testcase/2,
         end_per_suite/1,
         end_per_testcase/2
        ]).

%% Test cases
-export([tls_handshake_encoding/1,
         tls_handshake_extensions/1,
         tls_verify_signature_rejects_anon/1,
         tls_cipher_suite_names/1,
         tls_cipher_openssl_suite_names/1,
         tls_anon_cipher_suite_names/1,
         tls_anon_cipher_openssl_suite_names/1,
         tls_signature_algs/1,
         tls_unorded_chains/1,
         tls_extraneous_chain/1,
         tls_extraneous_chains/1,
         tls_extraneous_and_unorder_chains/1,
         tls_peer_chain_work_is_bounded/1,
         tls_client_cert_auth/1,
         tls_eccs/1
         ]).

%%--------------------------------------------------------------------
%% Common Test interface functions -----------------------------------
%%--------------------------------------------------------------------

all() ->
    [
     tls_handshake_encoding,
     tls_handshake_extensions,
     tls_verify_signature_rejects_anon,
     tls_cipher_suite_names,
     tls_cipher_openssl_suite_names,
     tls_anon_cipher_suite_names,
     tls_anon_cipher_openssl_suite_names,
     tls_signature_algs,
     tls_unorded_chains,
     tls_extraneous_chain,
     tls_extraneous_chains,
     tls_extraneous_and_unorder_chains,
     tls_peer_chain_work_is_bounded,
     tls_client_cert_auth,
     tls_eccs
    ].

%%--------------------------------------------------------------------
init_per_suite(Config) ->
    ct:timetrap({seconds, 20}),
    _ = application:stop(crypto),
    try application:start(crypto) of
	ok ->
            ssl_test_lib:clean_start(),
            ct_property_test:init_per_suite(Config)
    catch _:_ ->
	    {skip, "Crypto did not start"}
    end.

end_per_suite(_Config) ->
    ssl:stop(),
    application:stop(crypto).

init_per_testcase(_, Config0) ->
    Config0.

end_per_testcase(_TestCase, Config) ->
    Config.

%%--------------------------------------------------------------------
%% Test Cases --------------------------------------------------------
%%--------------------------------------------------------------------

%% Note: In manual test eqc can be replaced by proper to
%% use the proper tool instead.

tls_handshake_encoding(Config) when is_list(Config) ->
    %% manual test:  eqc:quickcheck(ssl_eqc_handshake:prop_tls_hs_encode_decode()).
    true =  ct_property_test:quickcheck(ssl_eqc_handshake:prop_tls_hs_encode_decode(),
                                        Config).
tls_handshake_extensions(Config) when is_list(Config) ->
    %% manual test:  eqc:quickcheck(ssl_eqc_handshake:prop_hello_ext_unwrap()).
    true =  ct_property_test:quickcheck(ssl_eqc_handshake:prop_hello_ext_unwrap(),
                                        Config).
tls_verify_signature_rejects_anon(Config) when is_list(Config) ->
    %% verify_signature/5 must never accept an anonymous hashsign
    %% on a non-anonymous suite (TLS-1.2 client server-auth bypass).
    %% manual test:
    %%   eqc:quickcheck(ssl_eqc_handshake:prop_verify_signature_rejects_anon()).
    true =  ct_property_test:quickcheck(
              ssl_eqc_handshake:prop_verify_signature_rejects_anon(),
              Config).
tls_cipher_suite_names(Config) when is_list(Config) ->
    %% manual test:  eqc:quickcheck(ssl_eqc_cipher_format:prop_tls_cipher_suite_rfc_name()).
    true =  ct_property_test:quickcheck(ssl_eqc_cipher_format:prop_tls_cipher_suite_rfc_name(),
                                        Config).

tls_cipher_openssl_suite_names(Config) when is_list(Config) ->
    %% manual test:  eqc:quickcheck(ssl_eqc_handshake:prop_tls_cipher_suite_openssl_name()).
    true =  ct_property_test:quickcheck(ssl_eqc_cipher_format:prop_tls_cipher_suite_openssl_name(),
                                        Config).
tls_anon_cipher_suite_names(Config) when is_list(Config) ->
    %% manual test:  eqc:quickcheck(ssl_eqc_cipher_format:prop_tls_cipher_suite_rfc_name()).
    true =  ct_property_test:quickcheck(ssl_eqc_cipher_format:prop_tls_anon_cipher_suite_rfc_name(),
                                        Config).

tls_anon_cipher_openssl_suite_names(Config) when is_list(Config) ->
    %% manual test:  eqc:quickcheck(ssl_eqc_handshake:prop_tls_cipher_suite_openssl_name()).
    true =  ct_property_test:quickcheck(ssl_eqc_cipher_format:prop_tls_anon_cipher_suite_openssl_name(),
                                        Config).

tls_signature_algs(Config) when is_list(Config) ->
    %% manual test:  eqc:quickcheck(ssl_eqc_handshake:prop_tls_signature_algs()).
    true =  ct_property_test:quickcheck(ssl_eqc_cipher_format:prop_tls_signature_algs(),
                                        Config).

tls_unorded_chains(Config) when is_list(Config) ->
    %% manual test:  eqc:quickcheck(ssl_eqc_chain:prop_tls_ordered_path("/tmp")).
    ssl:start(),
    PrivDir = proplists:get_value(priv_dir, Config),
    true =  ct_property_test:quickcheck(ssl_eqc_chain:prop_tls_unordered_path(PrivDir),
                                        Config).

tls_extraneous_chain(Config) when is_list(Config) ->
    %% manual test:  eqc:quickcheck(ssl_eqc_chain:prop_tls_ordered_path("/tmp")).
    ssl:start(),
    PrivDir = proplists:get_value(priv_dir, Config),
    true = ct_property_test:quickcheck(ssl_eqc_chain:prop_tls_extraneous_path(PrivDir),
                                        Config).

tls_extraneous_chains(Config) when is_list(Config) ->
    %% manual test:  eqc:quickcheck(ssl_eqc_chain:prop_tls_ordered_path()).
    ssl:start(),
    true = ct_property_test:quickcheck(ssl_eqc_chain:prop_tls_extraneous_paths(),
                                       Config).
tls_extraneous_and_unorder_chains(Config) when is_list(Config) ->
    %% manual test:  eqc:quickcheck(ssl_eqc_chain:prop_tls_ordered_path()).
    ssl:start(),
    true = ct_property_test:quickcheck(ssl_eqc_chain:prop_tls_extraneous_and_unordered_path(),
                                       Config).

tls_peer_chain_work_is_bounded(Config) when is_list(Config) ->
    %% manual test:  eqc:quickcheck(ssl_eqc_chain:prop_peer_chain_work_is_bounded()).
    true = ct_property_test:quickcheck(ssl_eqc_chain:prop_peer_chain_work_is_bounded(),
                                       Config).

tls_client_cert_auth(Config) when is_list(Config) ->
    %% manual test:  eqc:quickcheck(ssl_eqc_chain:prop_client_cert_auth()).
    ssl:start(),
    true = ct_property_test:quickcheck(ssl_eqc_chain:prop_client_cert_auth(),
                                       Config).
tls_eccs(Config) when is_list(Config) ->
    %% manual test:  eqc:quickcheck(ssl_eqc_ecc:prop_tls_ecc()).
    ssl:start(),
    true = ct_property_test:quickcheck(ssl_eqc_ecc:prop_tls_ecc(),
                                       Config).
