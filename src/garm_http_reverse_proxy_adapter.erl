%% -----------------------------------------------------------------------------
%%
%% Copyright (c) 2026 Xentelar Advanced Technologies. All Rights Reserved.
%%
%% This file is provided to you under the Apache License,
%% Version 2.0 (the "License"); you may not use this file
%% except in compliance with the License.  You may obtain
%% a copy of the License at
%%
%%   http://www.apache.org/licenses/LICENSE-2.0
%%
%% Unless required by applicable law or agreed to in writing,
%% software distributed under the License is distributed on an
%% "AS IS" BASIS, WITHOUT WARRANTIES OR CONDITIONS OF ANY
%% KIND, either express or implied.  See the License for the
%% specific language governing permissions and limitations
%% under the License.
%%
%% -----------------------------------------------------------------------------

-module(garm_http_reverse_proxy_adapter).

-behaviour(garm_adapter).

-include_lib("kernel/include/logger.hrl").

%% -----------------------------------------------------------------------------
%% public functions
%% -----------------------------------------------------------------------------

-export([start/2]).
-export([process/3]).

%% -----------------------------------------------------------------------------
%% @doc
%% -----------------------------------------------------------------------------
-spec start(binary(), map()) -> term().
start(DomainKey, OperationsCfg) ->
	?LOG_NOTICE(#{description => "Start adapter",
				operations => OperationsCfg,
				domain => DomainKey}),
	F = fun(Operation) ->
				[{OperationID, OperationCfg}] = maps:to_list(Operation),
				
				MsgPSec = maps:get(<<"msg_per_sec">>, OperationCfg, 1000),
				Timeout = maps:get(<<"timeout">>, OperationCfg, 60000),
				MaxConnections = maps:get(<<"max_connections">>, OperationCfg, 100),
				Options = [{timeout, Timeout}, {max_connections, MaxConnections}],
				
				ok = hackney_pool:start_pool(OperationID, Options),
				throttle:setup(OperationID, MsgPSec, per_second),

				?LOG_NOTICE(#{description => <<"HTTP reverse proxy [pool: ", OperationID/binary, "] was started">>,
										domain => DomainKey, operation_id => OperationID,
										timeout => Timeout, max_connections => MaxConnections, msg_per_sec => MsgPSec})
		end,
	lists:foreach(F, OperationsCfg).

%% -----------------------------------------------------------------------------
%% @doc
%% -----------------------------------------------------------------------------
-spec process(binary(), binary(), map()) -> tuple().
process(DomainKey, OperationID, Populated) ->

	{ok, Cfg} = garm_config:find(DomainKey),

	?LOG_DEBUG(#{description => "Process operation",
						domain => Cfg,
						op_id => OperationID,
						populated => Populated}),
            
	Headers = maps:get(<<"headers-ext">>, Populated),
	Bindings = maps:get(<<"bindings">>, Populated),
	Body = maps:get(<<"body">>, Populated),

	OpCfg = maps:get(OperationID, Cfg),

	case call(OperationID, Headers, Bindings, Body, OpCfg) of
		{ok, Status, RespHeaders} ->
			garm_http_response:build(Status, RespHeaders);

		{ok, Status, RespHeaders, ResBody} ->
			garm_http_response:build(Status, RespHeaders, ResBody);

		{error, Error, ErrorRespHeaders} ->
			garm_http_response:build(Error, ErrorRespHeaders)
	end.

%% -----------------------------------------------------------------------------
%% private functions
%% -----------------------------------------------------------------------------

%% -----------------------------------------------------------------------------
%% @doc
%% -----------------------------------------------------------------------------
-spec call(binary(), map(), map(), map(), map()) -> term().
call(OperationID, Headers, Bindings, Body, OpCfg) -> 
	Headers0 = maps:to_list(Headers),
	Payload = thoas:encode(Body),
	{Method, Url} = build_url(OpCfg),

	F = fun(K, V, Url0) ->
				K0 = list_to_binary([<<"{">>, K, <<"}">>]),
				binary:replace(Url0, K0, garm_utils:to_binary(V))
		end,

	Url1 = maps:fold(F, Url, Bindings),

	Options = [{pool, OperationID}],

	?LOG_DEBUG(#{description => "Call to host",
						method => Method,
						url => Url1,
						headers => Headers0,
						body => Payload}),

	case hackney:request(Method, Url1, Headers0, Payload, Options) of
		{ok, Status, RespHeaders, ClientRef} ->
			F0 = fun({K, V}, Acc) -> Acc#{K => V} end,
			RespHeaders0 = lists:foldl(F0, #{}, RespHeaders),
			case hackney:body(ClientRef) of
				{ok, ResBody} ->
					?LOG_DEBUG(#{description => "Response from host",
								status => Status, headers => RespHeaders,
								body => ResBody}),
					{ok, Status, RespHeaders0, ResBody};

				{error, {closed, Error0}} ->
					?LOG_ERROR(#{description => "The host shut down the response",
								status => Status, headers => RespHeaders, 
								error => Error0}),
					{error, Error0, RespHeaders0};

				{error, Error0} ->
					?LOG_ERROR(#{description => "Error while reading body response from host",
								status => Status, headers => RespHeaders, 
								error => Error0}),
					{error, Error0, RespHeaders0}
			end;

		{ok, Status, RespHeaders} ->
			F0 = fun({K, V}, Acc) -> Acc#{K => V} end,
			RespHeaders0 = lists:foldl(F0, #{}, RespHeaders),
			?LOG_DEBUG(#{description => "Response from host",
						status => Status, headers => RespHeaders,
						body => no_body}),
			{ok, Status, RespHeaders0};

		{error, Reason} ->
			?LOG_ERROR(#{description => "Call error",
								reason => Reason}),
      {error, Reason, #{}}

	end.

%% -----------------------------------------------------------------------------
%% @doc
%% -----------------------------------------------------------------------------
-spec build_url(map()) -> {binary(), binary()}.
build_url(OpCfg) ->
	#{
		<<"host">> := Host,
		<<"method">> := Method,
		<<"protocol">> := Protocol,
		<<"request">> := Req
	} = OpCfg,
	{Method, list_to_binary([Protocol, <<"://">>, Host, Req])}.
