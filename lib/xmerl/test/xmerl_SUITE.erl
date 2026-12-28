%%
%% %CopyrightBegin%
%%
%% SPDX-License-Identifier: Apache-2.0
%%
%% Copyright Ericsson AB 2008-2026. All Rights Reserved.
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
%%% Purpose : Test suite for the ASN.1 application

-module(xmerl_SUITE).

-compile(export_all).

%%----------------------------------------------------------------------
%% Include files
%%----------------------------------------------------------------------
-include_lib("common_test/include/ct.hrl").
%%-include("xmerl.hrl").
-include_lib("xmerl/include/xmerl.hrl").
-include_lib("kernel/include/file.hrl").


%%======================================================================
%% Tests
%%======================================================================

%%----------------------------------------------------------------------
%% Test groups
%%----------------------------------------------------------------------
all() ->
    [doctests,
     {group, cpd_tests}, xpath_text1, xpath_main,
     xpath_abbreviated_syntax, xpath_functions, xpath_relational,
     xpath_namespaces, ucs_is_incharset,
     {group, misc}, {group, eventp_tests},
     {group, ticket_tests}, {group, app_test},
     {group, appup_test}, {group, format_test}].

groups() ->
    [{cpd_tests, [],
      [cpd_invalid1, cpd_invalid1_index, cpd_invalid2_index,
       cpd_invalid_index3, cpd_invalid_is_layer,
       cpd_expl_provided_DTD]},
     {misc, [],
      [latin1_alias, syntax_bug1, syntax_bug2, syntax_bug3,
       pe_ref1, copyright, testXSEIF, export_simple1, export,
       export_cdata, export_comments,
       default_attrs_bug, xml_ns, scan_splits_string_bug,
       allow_entities_test]},
     {eventp_tests, [], [sax_parse_and_export]},
     {ticket_tests, [],
      [ticket_5998, ticket_7211, ticket_7214, ticket_7430,
       ticket_6873, ticket_7496, ticket_8156, ticket_8697,
       ticket_9411, ticket_9457, ticket_9664_schema, ticket_9664_dtd,
       ticket_20556_fetch_external_dtd]},
     {app_test, [], [{xmerl_app_test, all}]},
     {appup_test, [], [{xmerl_appup_test, all}]},
     {format_test, [], [formatter_pass,formatter_fail]}].

suite() ->
    [{timetrap,{minutes,10}}].

%%----------------------------------------------------------------------
%% Initializations
%%----------------------------------------------------------------------

init_per_suite(Config) ->
    file:set_cwd(datadir(Config)),
    ok=erl_tar:extract("cpd.tar.gz",[compressed]),
    ok=erl_tar:extract("misc.tar.gz",[compressed]),
    ok = change_mode(["cpd", "misc"]),
    file:set_cwd(filename:join(datadir(Config),xpath)),
    {ok, xpath_lib} = compile:file(xpath_lib, []),
    {ok, xpath_text} = compile:file(xpath_text, []),
    {ok, xpath_abbrev} = compile:file(xpath_abbrev, []),
    Config.


-ifndef(dont_rm_test_dirs).
end_per_suite(Config) ->
    file:set_cwd(datadir(Config)),
    ok = rm_files(["cpd", "misc"]),
    ok.

-else.
end_per_suite(_Config) ->
    ok.
-endif.


%% initialization before each testcase
init_per_testcase(_TestCase,Config) ->
    io:format("Config:~n~p",[Config]),
    {ok, _} = file:read_file_info(filename:join([privdir(Config)])),
    code:add_patha(privdir(Config)),
    Config.


%% clean up after each testcase
end_per_testcase(_Func,_Config) ->
    ok.


%%----------------------------------------------------------------------
%% Test cases
%%----------------------------------------------------------------------
doctests(_Config) ->
    Options = [{missing_tests, []}],
    ok = ct_doctest:module(xmerl, Options),
    ok = ct_doctest:module(xmerl_xpath, Options),
    ok = ct_doctest:module(xmerl_xs, Options).

cpd_invalid1(Config) ->
    file:set_cwd(datadir(Config)),
    case catch xmerl_scan:file(datadir_join(Config,[cpd,"cpd_test.xml"]),[{fetch_external_DTD, true}]) of
        {'EXIT',{fatal,Reason}} ->
            case Reason of
                {expected_markup,_Path,28,32} -> ok;
                _ -> {comment,"parsing changed behaviour"}
            end
    end.

cpd_invalid1_index(Config) ->
    file:set_cwd(datadir(Config)),
    case catch xmerl_scan:file(datadir_join(Config,[cpd,"cpd_index.xml"]),
                               [{fetch_external_DTD, true}]) of
        {'EXIT',{fatal,Reason}} ->
            case Reason of
                {{error,{whitespace_was_expected}},_Path,1,19} -> ok;
                _ -> {comment,"parsing changed behaviour"}
            end
    end.

cpd_invalid2_index(Config) ->
    file:set_cwd(datadir(Config)),
    case catch xmerl_scan:file(datadir_join(Config,[cpd,"cpd_index2.xml"]),
                               [{fetch_external_DTD, true}]) of
        {'EXIT',{fatal,Reason}} ->
            case Reason of
                {{invalid_target_name,_Ver},_Path,2,3} ->ok;
                _ -> {comment,"parsing changed behaviour"}
            end
    end.

cpd_invalid_index3(Config) ->
    file:set_cwd(datadir(Config)),
    case catch xmerl_scan:file(datadir_join(Config,[cpd,"cpd_index3.xml"]),
                               [{fetch_external_DTD, true}]) of
        {'EXIT',{fatal,Reason}} ->
            case Reason of
                {expected_markup,_Path,1,2} -> ok;
                _ -> {comment,"parsing changed behaviour"}
            end
    end.

cpd_invalid_is_layer(Config) ->
    file:set_cwd(datadir(Config)),
    case catch xmerl_scan:file(datadir_join(Config,[cpd,"is_layer2.xml"]),
                               [{fetch_external_DTD, true}]) of
        {'EXIT',{fatal,_Reason}} -> ok
    end.

cpd_expl_provided_DTD(Config) ->
    file:set_cwd(datadir(Config)),
    {#xmlElement{},[]} = xmerl_scan:file(datadir_join(Config,[cpd,"file_wo_DTD.xml"]),
                                         [{validation,true},{doctype_DTD,"separate_DTD.dtd"}]).

%%----------------------------------------------------------------------

xpath_text1(Config) ->
    file:set_cwd(filename:join(datadir(Config),xpath)),
    ok = xpath_text:one().

xpath_main(Config) ->
    file:set_cwd(filename:join(datadir(Config),xpath)),
    ok = xpath_lib:test().

xpath_abbreviated_syntax(Config) ->
    file:set_cwd(filename:join(datadir(Config),xpath)),
    ok = xpath_abbrev:test().

xpath_functions(Config) ->
    file:set_cwd(filename:join(datadir(Config),xpath)),
    ok = xpath_abbrev:functions().

xpath_relational(Config) ->
    file:set_cwd(filename:join(datadir(Config),xpath)),
    ok = xpath_abbrev:relational_operators().

xpath_namespaces(Config) ->
    file:set_cwd(filename:join(datadir(Config),xpath)),
    ok = xpath_abbrev:namespaces().

%%----------------------------------------------------------------------

latin1_alias(Config) ->
%    file:set_cwd(filename:join(datadir(Config),misc)),
    file:set_cwd(datadir(Config)),
    {_Elements,[]} = xmerl_scan:file(datadir_join(Config,[misc,"motorcycles.xml"]),
                                     [{validation,true},{fetch_external_DTD, true},
                                      {encoding,'iso-8859-1'}]).

syntax_bug1(Config) ->
    file:set_cwd(datadir(Config)),
    {fatal,{"expected one of: ?>, standalone, encoding",
            {file,'misc/syntax_bug1.xml'},{line,1},{col,21}}
    } = case catch xmerl_scan:file('misc/syntax_bug1.xml') of
            {'EXIT',Reason} ->
                Reason;
            Err -> Err
        end.

syntax_bug2(Config) ->
    file:set_cwd(datadir(Config)),
    {fatal,{"expected one of: ?>, whitespace_character",
            {file,'misc/syntax_bug2.xml'},{line,1},{col,20}}
    } = case catch xmerl_scan:file('misc/syntax_bug2.xml') of
            {'EXIT',Reason} ->
                Reason;
            Err -> Err
        end.

syntax_bug3(Config) ->
    file:set_cwd(datadir(Config)),
    {fatal,{{endtag_does_not_match,{was,obj,should_have_been,int}},
            {file,'misc/syntax_bug3.xml'},{line,4},{col,3}}
    } = case catch xmerl_scan:file('misc/syntax_bug3.xml') of
            {'EXIT',Reason} ->
                Reason;
            Err -> Err
        end.

default_attrs_bug(Config) ->
    file:set_cwd(datadir(Config)),
    Doc = "<!DOCTYPE doc [<!ATTLIST doc b CDATA \"default\">]>\n"
          "<doc a=\"explicit\"/>",
    {#xmlElement{attributes = [#xmlAttribute{name = a, value = "explicit"},
                               #xmlAttribute{name = b, value = "default"}]},
     []
    } = xmerl_scan:string(Doc, [{default_attrs, true}]),
    Doc2 = "<!DOCTYPE doc [<!ATTLIST doc b CDATA \"default\">]>\n"
           "<doc b=\"also explicit\" a=\"explicit\"/>",
    {#xmlElement{attributes = [#xmlAttribute{name = b, value = "also explicit"},
                               #xmlAttribute{name = a, value = "explicit"}]},
     []
    } = xmerl_scan:string(Doc2, [{default_attrs, true}]),
    ok.


xml_ns(_Config) ->
    Doc = "<?xml version='1.0'?>\n"
        "<doc xml:attr1=\"implicit xml ns\"/>",
    {#xmlElement{namespace=#xmlNamespace{default = [], nodes = []},
                 attributes = [#xmlAttribute{name = 'xml:attr1',
                                             expanded_name = {'http://www.w3.org/XML/1998/namespace',attr1},
                                             nsinfo = {"xml","attr1"},
                                             namespace = #xmlNamespace{default = [], nodes = []}}]},
     []
    } = xmerl_scan:string(Doc, [{namespace_conformant, true}]),
    Doc2 = "<?xml version='1.0'?>\n"
        "<doc xmlns:xml=\"http://www.w3.org/XML/1998/namespace\" xml:attr1=\"explicit xml ns\"/>",
    {#xmlElement{namespace=#xmlNamespace{default = [], nodes = [{"xml",'http://www.w3.org/XML/1998/namespace'}]},
                 attributes = [#xmlAttribute{name = 'xmlns:xml',
                                             expanded_name = {"xmlns","xml"},
                                             nsinfo = {"xmlns","xml"},
                                             namespace = #xmlNamespace{default = [],
                                                                       nodes = [{"xml",'http://www.w3.org/XML/1998/namespace'}]}},
                               #xmlAttribute{name = 'xml:attr1',
                                             expanded_name = {'http://www.w3.org/XML/1998/namespace',attr1},
                                             nsinfo = {"xml","attr1"},
                                             namespace = #xmlNamespace{default = [],
                                                                       nodes = [{"xml",'http://www.w3.org/XML/1998/namespace'}]}}]},
     []
    } = xmerl_scan:string(Doc2, [{namespace_conformant, true}]),
    ok.

scan_splits_string_bug(_Config) ->
    {#xmlElement{ content = [#xmlText{ value = "Jimmy Zöger" }] }, []}
        = xmerl_scan:string("<name>Jimmy Z&#246;ger</name>").

pe_ref1(Config) ->
    file:set_cwd(datadir(Config)),
    {#xmlElement{},[]} = xmerl_scan:file(datadir_join(Config,[misc,"PE_ref1.xml"]),
                                         [{allow_entities, true}, {validation,true},{fetch_external_DTD, true}]).

copyright(Config) ->
    file:set_cwd(datadir(Config)),
    {#xmlElement{},[]} = xmerl_scan:file(datadir_join(Config,[misc,"cprght.xml"]),[{validation,true},{fetch_external_DTD, true}]).

testXSEIF(Config) ->
    file:set_cwd(datadir(Config)),
    {#xmlElement{},[]} = xmerl_scan:file(datadir_join(Config,[misc,"ReplBoard_1_1543-CNA11313Uen.xml"]),
                                         [{allow_entities, true}, {validation,true},{fetch_external_DTD, true}]).

export_simple1(_Config) ->
    Simple = simple(),
    Res = xmerl:export_simple(Simple,xmerl_xml,[{title, "Doc Title"}]),
    "<?xml version="++_ = lists:flatten(Res),

    %% Use of fun in simple content OTP-6679
    Simple2 = simple2(),
    Res2 = xmerl:export_simple(Simple2,xmerl_xml,[{title,"Doc Title"}]),
    true = (Res2 =:= Res),
    ok.

export(Config) ->
    DataDir = datadir(Config),
    Prolog = ["<?xml version=\"1.0\" encoding=\"utf-8\" ?>\n<!DOCTYPE motorcycles SYSTEM \"motorcycles.dtd\">\n"],
    TestFile = filename:join([DataDir,"misc","motorcycles.xml"]),
    {E,_} = xmerl_scan:file(TestFile),
    Exported = xmerl:export([E],xmerl_xml,[{prolog,Prolog}]),
    B = list_to_binary(Exported++"\n"),
    {ok, B} = file:read_file(TestFile),
    ok.

export_cdata(_Config) ->
    InData = <<"<?xml version=\"1.0\" encoding=\"UTF-8\"?>
<doc>
   <a>Test...</a>
   <b><![CDATA[
<c>Test</c>
]]></b>
</doc>">>,
    Prolog = ["<?xml version=\"1.0\" encoding=\"UTF-8\"?>\n"],
    {E,_} = xmerl_scan:string(binary:bin_to_list(InData)),
    Exported = xmerl:export([E],xmerl_xml,[{prolog,Prolog}]),
    InData = list_to_binary(Exported),
    ok.

export_comments(Config) ->
    InData = <<"<?xml version=\"1.0\" encoding=\"UTF-8\"?>
<doc>
    <!-- top comment --><a>Test...</a>
    <!-- bottom comment --></doc>">>,
    Prolog = ["<?xml version=\"1.0\" encoding=\"UTF-8\"?>\n"],
    {E, _} = xmerl_scan:string(binary:bin_to_list(InData)),
    Exported = xmerl:export([E],xmerl_xml,[{prolog,Prolog}]),
    InData = list_to_binary(Exported),
    ok.

%%----------------------------------------------------------------------

sax_parse_and_export(Config) ->
    ok = sax_parse_export_xml_big(Config),
    ok = sax_parse_export_xml_small(Config).

%%----------------------------------------------------------------------

sax_parse_export_xml_big(Config) ->
    DataDir = datadir(Config),
    OutDir = privdir(Config),
    io:format("DataDir: ~p~n,OutDir:~p~n",[DataDir,OutDir]),
    CMOMxml = filename:join([DataDir,"eventp","CMOM.xml"]),
    {Ex,[]} = xmerl_eventp:file_sax(CMOMxml, xmerl_xml,[],[{allow_entities, true}]),
    OutFile = filename:join([OutDir,"cmom"]),
    file:delete(OutFile),
    StubFile = filename:join([DataDir,"eventp","CelloMOM.stub"]),
    {ok,Bin} = file:read_file(StubFile),
    {ok,IO} = file:open(OutFile,[write,append]),
    ok = file:write(IO,Bin),
    ok = io:format(IO,"~s~n~n",[lists:flatten(Ex)]),
    ok = file:close(IO),
    {ok,CmpBin1} = file:read_file(OutFile),
    {ok,CmpBin1} = file:read_file(CMOMxml),
    ok.

sax_parse_export_xml_small(Config) ->
    DataDir = datadir(Config),
    OutDir = privdir(Config),
    Wurfl_xml = filename:join([DataDir,"eventp","wurfl.xml"]),
    {Ex,[]} = xmerl_eventp:file_sax(Wurfl_xml, xmerl_xml,[],[{allow_entities, true}]),
    OutFile = filename:join([OutDir,"wrfl"]),
    file:delete(OutFile),
    StubFile = filename:join([DataDir,"eventp","wurfl.stub"]),
    {ok,Bin} = file:read_file(StubFile),
    {ok,IO} = file:open(OutFile,[write,append]),
    ok = file:write(IO,Bin),
    ok = io:format(IO,"~s~n",[lists:flatten(Ex)]),
    ok = file:close(IO),
    {ok,CmpBin1} = file:read_file(OutFile),
    {ok,CmpBin1} = file:read_file(Wurfl_xml),
    ok.

simple() ->
    [{document,
      [{title, "Doc Title"}, {author, "Ulf Wiger"}],
      [{section,
	[{heading, "heading1"}],
	[{'P', ["This is a paragraph of text."]},
	 {section,
	  [{heading, "heading2"}],
	  [{'P', ["This is another paragraph."]},
	   {table,
	    [{border, 1}],
	    [{heading,
	      [{col, ["head1"]},
	       {col, ["head2"]}]},
	     {row,
	      [{col, ["col11"]},
	       {col, ["col12"]}]},
	     {row,
	      [{col, ["col21"]},
	       {col, ["col22"]}]}]}]}]}]}].


simple2() ->
    GenC = fun ?MODULE:generate_section/1,
    GenA = fun ?MODULE:generate_attr_title/1,
    [{document,[{GenA,2}],[{GenC,1}]}].

generate_attr_title(0) ->
    done;
generate_attr_title(1) ->
    {{title,"Doc Title"},0};
generate_attr_title(2) ->
    {{author, "Ulf Wiger"},1}.
generate_section(0) ->
    done;
generate_section(N) ->
    GenC = fun ?MODULE:generate_section_content/1,
    GenA = fun ?MODULE:generate_section_attribute/1,
    {{section,[{GenA,1}],[{GenC,2}]},N-1}.

generate_section_attribute(0) ->
    done;
generate_section_attribute(N) ->
    {{heading, "heading1"},N-1}.


generate_subsection_content(0) ->
    done;
generate_subsection_content(1) ->
    {{'P',["This is another paragraph."]},0};
generate_subsection_content(N) ->
    {{table,[{fun ?MODULE:generate_border_attribute/1,1}],
      [{fun ?MODULE:generate_table_content/1,2}]},N-1}.
generate_section_content(0) ->
    done;
generate_section_content(1) ->
    {{'P',["This is a paragraph of text."]},0};
generate_section_content(N) ->
    {{section,[{heading,"heading2"}],
      [{fun ?MODULE:generate_subsection_content/1,2}]},N-1}.
generate_border_attribute(0) ->
    done;
generate_border_attribute(N) ->
    {{border,N},N-1}.
generate_table_content(0) ->
    done;
generate_table_content(1) ->
    {{fun ?MODULE:generate_heading/1,1},0};
generate_table_content(N) ->
    {{fun ?MODULE:generate_row/1, {2,2}},N-1}.
generate_row({0,_}) ->
    done;
generate_row(N) ->
    UpdateS = fun({2,_}) -> {1,2};(_) -> {0,0} end,
    {{row,[{fun ?MODULE:generate_row_col/1, N}]},UpdateS(N)}.
generate_row_col({_,0}) ->
    done;
generate_row_col(N={C,R}) ->
    UpdateS = fun({X,Y}) -> {X,Y-1} end,
    {{col,[lists:concat(["col",C,R])]},UpdateS(N)}.
generate_heading(0) ->
    done;
generate_heading(N) ->
    {{heading,[{fun ?MODULE:generate_heading_col/1,2}]},N-1}.
generate_heading_col(0) ->
    done;
generate_heading_col(N) ->
    {{col,[lists:concat(["head",N])]},N-1}.

%%----------------------------------------------------------------------
%% Ticket Tests
%%----------------------------------------------------------------------

%%
%% ticket_5998
%%
%% A Kleene Closure child in a sequence consumed all following
%% child's. This problem has been fixed.
%%
ticket_5998(Config) ->
    DataDir = datadir(Config),
    %% First fix is tested by case syntax_bug2.

    ok =
        case catch xmerl_scan:file(filename:join([DataDir,misc,"ticket_5998_2.xml"])) of
            {'EXIT',{fatal,Reason1}} ->
                case Reason1 of
                    {{endtag_does_not_match,
                      {was,obj,should_have_been,int}},
                     _,_,_} -> ok;
                    _ -> {comment,"parsing changed behaviour"}
                end
        end,

    ok =
        case catch xmerl_scan:file(filename:join([DataDir,misc,"ticket_5998_3.xml"])) of
            {'EXIT',{fatal,Reason2}} ->
                case Reason2 of
                    {"expected one of: ?>, standalone, encoding",
                     _,_,_} -> ok;
                    _ -> {comment,"parsing changed behaviour"}
                end
        end.


%%
%% ticket_7211
%%
%% A Kleene Closure child in a sequence consumed all following
%% child's. This problem has been fixed.
%%
ticket_7211(Config) ->
    DataDir = datadir(Config),
    {E,[]} = xmerl_scan:file(filename:join([DataDir,misc,"notes2.xml"]),
                             [{fetch_path,[filename:join([DataDir,misc,erlang_docs_dtd])]},
                              {allow_entities, true}, {validation,dtd},{fetch_external_DTD, true}]),

    ok = case E of
             Rec when is_record(Rec,xmlElement) ->
                 ok;
             _ ->
                 E
         end,

    {E2,[]} = xmerl_scan:file(filename:join([DataDir,misc,"XS.xml"]),
                              [{fetch_path,[filename:join([DataDir,misc,erlang_docs_dtd])]},
                               {validation,dtd}, {allow_entities, true},{fetch_external_DTD, true}]),

    ok = case E2 of
             Rec2 when is_record(Rec2,xmlElement) ->
                 ok;
             _ ->
                 E2
         end.

%%
%% ticket_7214
%%
%% Now validating xhtml1-transitional.dtd.
%% A certain contentspec with a succeeding choice, that didn't match
%% all content, followed by other child elements caused a
%% failure. This is now corrected.
%%
ticket_7214(Config) ->
    DataDir = datadir(Config),

    {E,[]} = xmerl_scan:file(filename:join([DataDir,misc,'block_tags.html']),
                             [{validation,dtd},{allow_entities, true},{fetch_external_DTD, true},
                              {fetch_path,[filename:join([DataDir,misc,erlang_docs_dtd])]}]),

    ok = case E of
             Rec when is_record(Rec,xmlElement) ->
                 ok;
             _ ->
                 E
         end.

%%
%% ticket_7430
%%
%% Problem with contents of numeric character references followed by
%% UTF-8 characters..
%%
ticket_7430(_Config) ->
    %%DataDir = datadir(Config),

    {E,[]} = xmerl_scan:string("<a>\303\251&#xD;\303\251</a>",[{encoding,'utf-8'}]),

    ok = case E of
             {xmlElement,a,a,[],
              {xmlNamespace,[],[]},
              [],1,[],
              [{xmlText,[{a,1}],1,[],"é\né",text}],
              [],_,undeclared} ->
                 ok;
             _ ->
                 E
         end.

ticket_6873(Config) ->
    file:set_cwd(filename:join(datadir(Config),xpath)),
    ok = xpath_abbrev:ticket_6873(),
    ok = xpath_lib:ticket_6873().

ticket_7496(Config) ->
    file:set_cwd(filename:join(datadir(Config),xpath)),
    ok = xpath_abbrev:ticket_7496().

ticket_8156(_Config) ->
    {ftp,{[],[]},"testmachine1",21,"/w.erl"} = xmerl_uri:parse("ftp://testmachine1/w.erl"),
    {ftp,{"user",[]},"testmachine1",21,"/w.erl"} = xmerl_uri:parse("ftp://user@testmachine1/w.erl"),
    {ftp,{"user","hello"},"testmachine1",21,"/w.erl"} = xmerl_uri:parse("ftp://user:hello@testmachine1/w.erl"),
    {ftp,{[],[]},"testmachine1",3000,"/w.erl"} = xmerl_uri:parse("ftp://testmachine1:3000/w.erl"),
    {ftp,{"user","hello"},"testmachine1",3000,"/w.erl"} = xmerl_uri:parse("ftp://user:hello@testmachine1:3000/w.erl"),
    ok.

%% Test that xmerl_scan can decode unicode entities properly
ticket_8697(_Config) ->
    {UTF8Output, []} = xmerl_scan:string("<?xml version=\"1\" ?>\n<text>" ++ [229, 145, 156] ++ "</text>"),
    #xmlElement{content = [#xmlText{value = UTF8Text}]} = UTF8Output,
    [16#545C] = UTF8Text,
    {DecEntityOutput, []} = xmerl_scan:string("<?xml version=\"1\" ?>\n<text>&#21596;</text>"),
    #xmlElement{content = [#xmlText{value = DecEntityText}]} = DecEntityOutput,
    [21596] = DecEntityText,
    {HexEntityOutput, []} = xmerl_scan:string("<?xml version=\"1\" ?>\n<text>&#x545C;</text>"),
    #xmlElement{content = [#xmlText{value = HexEntityText}]} = HexEntityOutput,
    [16#545C] = HexEntityText,
    ok.

%% Test that xmerl_scan handles attribute that contains for example &quot
ticket_9411(Config) ->
    DataDir = datadir(Config),

    {ok, Schema} = xmerl_xsd:process_schema(filename:join([DataDir,"misc/ticket_9411.xsd"])),
    {ok, Bin} = file:read_file(filename:join([DataDir,"misc/ticket_9411.xml"])),
    Xml = erlang:binary_to_list(Bin),
    {E, _} = xmerl_scan:string(Xml),
    {E, _} = xmerl_xsd:validate(E, Schema).

%% Test that xmerl_scan handles continuation correct when current input runs out at the end of an attribute value
ticket_9457(_Config) ->
    Opts = [{continuation_fun, fun ticket_9457_cont/3, start}, {space, normalize}],
    {_E, _} = xmerl_scan:string([], Opts).

ticket_9457_cont(Continue, Exception, GlobalState) ->
    case xmerl_scan:cont_state(GlobalState) of
	start ->
	    G1 = xmerl_scan:cont_state(next, GlobalState),
	    Bytes = "<?xml version=\"1.0\" ?>\r\n<item a=\"b\"",
	    Continue(Bytes, G1);
	next ->
	    G1 = xmerl_scan:cont_state(last, GlobalState),
	    Bytes = ">blah</item>\r\n",
	    Continue(Bytes, G1);
	_ ->
	    Exception(GlobalState)
    end.


%% Test that comments are handled correct with
ticket_9664_schema(Config) ->
    {E, _} = xmerl_scan:file(datadir_join(Config,[misc,"ticket_9664_schema.xml"]),[]),
    {ok, S} = xmerl_xsd:process_schema(datadir_join(Config,[misc,"motorcycles.xsd"])),
    {E1, _} = xmerl_xsd:validate(E, S),

    {E1,_} = xmerl_xsd:process_validate(datadir_join(Config,[misc,"motorcycles.xsd"]),E,[]),

    {E1,_} = xmerl_scan:file(datadir_join(Config,[misc,"ticket_9664_schema.xml"]),
                             [{schemaLocation, [{"mc", "motorcycles.xsd"}]},
                              {validation, schema}]),
    ok.

%% Test that comments are handled correct with
ticket_9664_dtd(Config) ->
    {E, _} = xmerl_scan:file(datadir_join(Config,[misc,"ticket_9664_dtd.xml"]),[]),
    {E, _} = xmerl_scan:file(datadir_join(Config,[misc,"ticket_9664_dtd.xml"]),
                             [{validation, true},{fetch_external_DTD, true}]),
    ok.


allow_entities_test(Config) ->
    DataDir = proplists:get_value(data_dir, Config),
    File = filename:join(DataDir, "lol_1_test.xml"), %% Depth 9
    %% Disallow entities
    try xmerl_scan:file(File, [{allow_entities, false}]) of
        Result -> ct:fail({unexpected_result, Result})
    catch
          exit:{fatal, {{error, entities_not_allowed}, _, _, _}} -> ok
    end.

%% Test that checks that the options turn off the fetching of an external DTD
%% To test this an XMl file that dont fulfills the DTD is used
%% so if DTD fetched it will be an error and the if not fetched
%% the file is parsed correctly.
ticket_20556_fetch_external_dtd(Config) ->
    DataDir = proplists:get_value(data_dir, Config),
    File = filename:join(DataDir, "ticket_20556.xml"),

    %% Default: no validation and no fetch of external DTD
    %% No DTD fetched
    io:format("Validation=off fetch_external_DTD=false\n\n", []),
    {#xmlElement{}, _} = xmerl_scan:file(File, []),

    %% Validation turned off fetch_external_DTD turned on
    %% DTD fetched and used for entity checks no validation
    io:format("Validation=off fetch_external_DTD=true\n\n", []),
    {#xmlElement{}, _} = xmerl_scan:file(File, [{fetch_external_DTD, true}]),
    
    %% Validation turned on but the fetch_external_DTD turned off
    %% Should try validation but not fetching the external DTD
    io:format("Validation=dtd fetch_external_DTD=false\n\n", []),
    try xmerl_scan:file(File, [{validation, dtd}, {fetch_external_DTD, false}]) of
        Result1 -> ct:fail({unexpected_result, Result1})
    catch
        exit:{fatal, {{error,{error_missing_element_declaration_in_DTD, ticket_20556}},_,_,_}} -> ok
    end,

    %% Both validation and fetch_external_DTD turned on
    io:format("Validation=dtd fetch_external_DTD=true\n\n", []),
    try xmerl_scan:file(File, [{validation, dtd}, {fetch_external_DTD, true}]) of
        Result2 -> ct:fail({unexpected_result, Result2})
    catch
        exit:{fatal, {{error,{error_missing_element_declaration_in_DTD, a}},_,_,_}} -> ok
    end,

    %% Validation turned off and fetch_external_DTD turned off
    %% and get DTD through option
    io:format("Validation=off fetch_external_DTD=false, provided DTD\n\n", []),
    {#xmlElement{}, _} = xmerl_scan:file(File, [{doctype_DTD, "ticket_20556_2.dtd"}]),

    %% Validation turned off and fetch_external_DTD turned on
    %% and get DTD through option
    io:format("Validation=off fetch_external_DTD=true, provided DTD\n\n", []),
    {#xmlElement{}, _} = xmerl_scan:file(File, [{fetch_external_DTD, true}, {doctype_DTD, "ticket_20556_2.dtd"}]),

    %% Validation turned on and fetch_external_DTD turned off
    %% and get DTD through option
    io:format("Validation=dtd fetch_external_DTD=false, provided DTD\n\n", []),
    try xmerl_scan:file(File, [{validation, dtd}, {doctype_DTD, "ticket_20556_2.dtd"}]) of
        Result3 -> ct:fail({unexpected_result, Result3})
    catch
        exit:{fatal, {{error,{error_missing_element_declaration_in_DTD, c}},_,_,_}} -> ok
    end,

    %% Validation turned on and fetch_external_DTD turned on
    %% and get DTD through option
    io:format("Validation=dtd fetch_external_DTD=true, provided DTD\n\n", []),
    try xmerl_scan:file(File, [{validation, dtd}, {fetch_external_DTD, true}, {doctype_DTD, "ticket_20556_2.dtd"}]) of
        Result4 -> ct:fail({unexpected_result, Result4})
    catch
        exit:{fatal, {{error,{error_missing_element_declaration_in_DTD, a}},_,_,_}} -> ok
    end,

    ok.

%% Regression: xmerl_ucs:is_incharset/2 crashed with a case_clause on a
%% multi-character list for charsets handled via to_unicode/2 (e.g. utf-8),
%% because the clause only matched a single-element result.
ucs_is_incharset(_Config) ->
    true = xmerl_ucs:is_incharset("abc", 'utf-8'),
    true = xmerl_ucs:is_incharset("a", 'utf-8'),
    true = xmerl_ucs:is_incharset("abc", 'iso-8859-1'),
    false = xmerl_ucs:is_incharset([256, 257], 'iso-8859-1'),
    ok.

%%======================================================================
%% Support Functions
%%======================================================================

%% Dir is a directory
rm_f_(Dir) ->
    {ok,CWD} = file:get_cwd(),
    {ok,FileList} = file:list_dir(Dir),
    file:set_cwd(filename:join([CWD,Dir])),
    rm_files(FileList),
    file:set_cwd(CWD),
    ? line ok = file:del_dir(Dir).

rm_files([])->
    ok;
rm_files([F|Fs]) ->
    case filelib:is_dir(F) of
	true ->
	    rm_f_(F);
	_ ->
	    ok = file:delete(F)
    end,
    rm_files(Fs).

change_mode(Files) ->
    change_mode3(Files).
change_mode2(Dir)->
    {ok,CWD} = file:get_cwd(),
    {ok,FileList} = file:list_dir(Dir),
    file:set_cwd(filename:join([CWD,Dir])),
    change_mode3(FileList),
    file:set_cwd(CWD).
change_mode3([]) ->
    ok;
change_mode3([F|Fs]) ->
    case filelib:is_dir(F) of
        true ->
            chmod(F),
            change_mode2(F);
        _ ->
            chmod(F)
    end,
    change_mode3(Fs).

chmod(F) ->
    case file:read_file_info(F) of
	{ok,FileInfo} ->
	    Mode= FileInfo#file_info.mode,
	    file:write_file_info(F,FileInfo#file_info{mode=8#00777 bor Mode});
	_ ->
	    ok
    end.

privdir(Config) ->
    proplists:get_value(priv_dir, Config).
datadir(Config) ->
    proplists:get_value(data_dir, Config).

datadir_join(Config,Files) ->
    filename:join([datadir(Config)|Files]).

%%======================================================================
%% New formatter tests input/output
%%======================================================================

html() ->
    "<!DOCTYPE html PUBLIC \"-//W3C//DTD XHTML 1.0 Strict//EN\" \"DTD/xhtml1-strict.dtd\"><html>"
    "<head><title>Doc Title</title><author>Ulf Wiger</author></head>"
    "<h1>heading1</h1>"
    "<p>This is a paragraph of text.</p>"
    "<h2>heading2</h2>"
    "<p>This is another paragraph.</p>"
    "<table>"
    "<thead><tr><td>head1</td><td>head2</td></tr></thead>"
    "<tr><td>col11</td><td>col122</td></tr>"
    "<tr><td>col21</td><td>col122</td></tr>"
    "</table>"
    "</html>".

html_indented() ->
    "<?xml version=\"1.0\"?>"
    "\n<html>"
    "\n  <head>"
    "\n    <title>Doc Title</title>"
    "\n    <author>Ulf Wiger</author>"
    "\n  </head>"
    "\n  <h1>heading1</h1>"
    "\n  <p>This is a paragraph of text.</p>"
    "\n  <h2>heading2</h2>"
    "\n  <p>This is another paragraph.</p>"
    "\n  <table>"
    "\n    <thead>"
    "\n      <tr>"
    "\n        <td>head1</td>"
    "\n        <td>head2</td>"
    "\n      </tr>"
    "\n    </thead>"
    "\n    <tr>"
    "\n      <td>col11</td>"
    "\n      <td>col122</td>"
    "\n    </tr>"
    "\n    <tr>"
    "\n      <td>col21</td>"
    "\n      <td>col122</td>"
    "\n    </tr>"
    "\n  </table>"
    "\n</html>".

xml_namespace() ->
    "<?xml version=\"1.0\"?>"
    "<!-- initially, the default namespace is \"books\" -->"
    "<book xmlns='urn:loc.gov:books' xmlns:isbn='urn:ISBN:0-395-36341-6'>"
    "<title>Cheaper by the Dozen</title>"
    "<isbn:number>1568491379</isbn:number>"
    "<notes>"
    "<!-- make HTML the default namespace for some comments -->"
    "<p xmlns='urn:w3-org-ns:HTML'>"
    "This is a <i>funny</i> book!"
    "</p>"
    "</notes>"
    "</book>".

xml_namespace_indented() ->
  "<?xml version=\"1.0\"?>"
  "\n<book xmlns=\"urn:loc.gov:books\" xmlns:isbn=\"urn:ISBN:0-395-36341-6\">"
  "\n  <title>Cheaper by the Dozen</title>"
  "\n  <isbn:number>1568491379</isbn:number>"
  "\n  <notes>"
  "\n    <!-- make HTML the default namespace for some comments -->"
  "\n    <p xmlns=\"urn:w3-org-ns:HTML\">This is a <i>funny</i> book!</p>"
  "\n  </notes>"
  "\n</book>".

output_element_to_str(E) ->
    Output = xmerl:export([E], xmerl_xml_indent),
    [Str] = io_lib:format("~s", [lists:flatten(Output)]),
    Str.

%%======================================================================
%% New formatter tests
%%======================================================================
formatter_pass(_Config) ->

    FetchFun = fun(_DTDSpec, S) -> {ok, not_fetched, S} end,
    %% Generate based on namespace-example
    {Ns, _} = xmerl_scan:string(xml_namespace(), [{fetch_fun, FetchFun}]),
    GNs = output_element_to_str(Ns),
    INs = xml_namespace_indented(),
    INs = GNs,

    %% Generate based on html-example
    {Html, _} = xmerl_scan:string(html(), [{fetch_fun, FetchFun}]),
    GHtml = output_element_to_str(Html),
    IHtml = html_indented(),
    GHtml = IHtml,
    ok.

formatter_fail(_Config) ->
    ok.
