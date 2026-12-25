{******************************************************************************}
{                                                                              }
{  Delphi MCP Connect Library                                                  }
{                                                                              }
{  Copyright (c) Paolo Rossi <dev@paolorossi.net>                              }
{                Luca Minuti <code@lucaminuti.it>                              }
{                                                                              }
{  All rights reserved.                                                        }
{                                                                              }
{  https://github.com/delphi-blocks/MCPConnect                                 }
{                                                                              }
{  Licensed under the MIT license                                              }
{                                                                              }
{******************************************************************************}
unit MCPConnect.Client.UriTemplate;

interface

{$I MCPConnect.inc}

uses
  MCPConnect.MCP.UriTemplate;

type
  /// <summary>
  ///   For a client, that needs only this name: the class is in a unit of its own because the server uses it too.
  /// </summary>
  TMCPUriTemplate = MCPConnect.MCP.UriTemplate.TMCPUriTemplate;

implementation

end.
