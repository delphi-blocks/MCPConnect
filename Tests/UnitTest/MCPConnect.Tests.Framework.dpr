{******************************************************************************}
{                                                                              }
{  Delphi MCP Connect Library                                                  }
{                                                                              }
{  Copyright (c) Paolo Rossi <dev@paolorossi.net>                              }
{                Luca Minuti <code@lucaminuti.it>                              }
{  All rights reserved.                                                        }
{                                                                              }
{  https://github.com/delphi-blocks/MCPConnect                                 }
{                                                                              }
{  Licensed under the MIT license                                              }
{                                                                              }
{******************************************************************************}
program MCPConnect.Tests.Framework;

{$IFNDEF DEBUG}
{$IFNDEF TESTINSIGHT}
{$APPTYPE CONSOLE}
{$ENDIF}
{$ENDIF}
{$STRONGLINKTYPES ON}
uses
  System.SysUtils,
  {$IFDEF TESTINSIGHT}
  TestInsight.DUnitX,
  {$ENDIF }
  {$IFDEF DEBUG}
  DUnitX.Loggers.GUI.VCL,
  {$ENDIF }
  DUnitX.Loggers.Console,
  DUnitX.Loggers.Xml.NUnit,
  DUnitX.TestFramework,
  MCPConnect.Configuration.Auth in '..\..\Source\MCPConnect.Configuration.Auth.pas',
  MCPConnect.Configuration.Core in '..\..\Source\MCPConnect.Configuration.Core.pas',
  MCPConnect.Configuration.MCP in '..\..\Source\MCPConnect.Configuration.MCP.pas',
  MCPConnect.Configuration.Neon in '..\..\Source\MCPConnect.Configuration.Neon.pas',
  MCPConnect.Configuration.Storage in '..\..\Source\MCPConnect.Configuration.Storage.pas',
  MCPConnect.JRPC.Middleware in '..\..\Source\MCPConnect.JRPC.Middleware.pas',
  MCPConnect.MCP.Attributes in '..\..\Source\MCPConnect.MCP.Attributes.pas',
  MCPConnect.MCP.Authorization in '..\..\Source\MCPConnect.MCP.Authorization.pas',
  MCPConnect.MCP.Middleware in '..\..\Source\MCPConnect.MCP.Middleware.pas',
  MCPConnect.MCP.Middleware.Default in '..\..\Source\MCPConnect.MCP.Middleware.Default.pas',
  MCPConnect.MCP.Middleware.Headers in '..\..\Source\MCPConnect.MCP.Middleware.Headers.pas',
  MCPConnect.MCP.Middleware.RequestMeta in '..\..\Source\MCPConnect.MCP.Middleware.RequestMeta.pas',
  MCPConnect.MCP.Middleware.OAuth in '..\..\Source\MCPConnect.MCP.Middleware.OAuth.pas',
  MCPConnect.MCP.Middleware.Caching in '..\..\Source\MCPConnect.MCP.Middleware.Caching.pas',
  MCPConnect.MCP.Invoker in '..\..\Source\MCPConnect.MCP.Invoker.pas',
  MCPConnect.MCP.Types.Prompts in '..\..\Source\MCPConnect.MCP.Types.Prompts.pas',
  MCPConnect.MCP.Types.Resources in '..\..\Source\MCPConnect.MCP.Types.Resources.pas',
  MCPConnect.MCP.Types.Subscriptions in '..\..\Source\MCPConnect.MCP.Types.Subscriptions.pas',
  MCPConnect.MCP.Types.Tools in '..\..\Source\MCPConnect.MCP.Types.Tools.pas',
  MCPConnect.MCP.UriTemplate in '..\..\Source\MCPConnect.MCP.UriTemplate.pas',
  MCPConnect.MCP.Types.Mrtr in '..\..\Source\MCPConnect.MCP.Types.Mrtr.pas',
  MCPConnect.MCP.Types.Base in '..\..\Source\MCPConnect.MCP.Types.Base.pas',
  MCPConnect.MCP.Types.Completion in '..\..\Source\MCPConnect.MCP.Types.Completion.pas',
  MCPConnect.MCP.Types.Elicitation in '..\..\Source\MCPConnect.MCP.Types.Elicitation.pas',
  MCPConnect.MCP.Types.Notifications in '..\..\Source\MCPConnect.MCP.Types.Notifications.pas',
  MCPConnect.MCP.Types.Errors in '..\..\Source\MCPConnect.MCP.Types.Errors.pas',
  MCPConnect.Client in '..\..\Source\MCPConnect.Client.pas',
  MCPConnect.Client.Transport.HTTP in '..\..\Source\MCPConnect.Client.Transport.HTTP.pas',
  MCPConnect.Client.ResultCheck in '..\..\Source\MCPConnect.Client.ResultCheck.pas',
  MCPConnect.Client.ModelMessages in '..\..\Source\MCPConnect.Client.ModelMessages.pas',
  MCPConnect.Client.ModelTools in '..\..\Source\MCPConnect.Client.ModelTools.pas',
  MCPConnect.Client.Auth in '..\..\Source\MCPConnect.Client.Auth.pas',
  MCPConnect.Client.Auth.Loopback in '..\..\Source\MCPConnect.Client.Auth.Loopback.pas',
  MCPConnect.Client.Auth.Store in '..\..\Source\MCPConnect.Client.Auth.Store.pas',
  MCPConnect.Client.UriTemplate in '..\..\Source\MCPConnect.Client.UriTemplate.pas',
  MCPConnect.Client.Transport.Stdio in '..\..\Source\MCPConnect.Client.Transport.Stdio.pas',
  MCPConnect.Transport.Stdio in '..\..\Source\MCPConnect.Transport.Stdio.pas',
  MCPConnect.MCP.Response in '..\..\Source\MCPConnect.MCP.Response.pas',
  MCPConnect.MCP.Server in '..\..\Source\MCPConnect.MCP.Server.pas',
  MCPConnect.MCP.Server.Api in '..\..\Source\MCPConnect.MCP.Server.Api.pas',
  MCPConnect.Security.Jwks in '..\..\Source\MCPConnect.Security.Jwks.pas',
  MCPConnect.Security.Token in '..\..\Source\MCPConnect.Security.Token.pas',
  MCPConnect.Security.Token.JOSE in '..\..\Source\MCPConnect.Security.Token.JOSE.pas',
  MCPConnect.Content.Writers in '..\..\Source\MCPConnect.Content.Writers.pas',
  MCPConnect.Transport.AcceptParser in '..\..\Source\MCPConnect.Transport.AcceptParser.pas',
  MCPConnect.Transport.MediaType in '..\..\Source\MCPConnect.Transport.MediaType.pas',
  MCPConnect.Transport.Base in '..\..\Source\MCPConnect.Transport.Base.pas',
  MCPConnect.Logging.Memory in '..\..\Source\MCPConnect.Logging.Memory.pas',
  MCPConnect.Metrics in '..\..\Source\MCPConnect.Metrics.pas',
  MCPConnect.Metrics.Exporters in '..\..\Source\MCPConnect.Metrics.Exporters.pas',
  MCPConnect.Metrics.Exporters.Files in '..\..\Source\MCPConnect.Metrics.Exporters.Files.pas',
  MCPConnect.Storage in '..\..\Source\MCPConnect.Storage.pas',
  MCPConnect.Tests.JRPC.Core in 'MCPConnect.Tests.JRPC.Core.pas',
  MCPConnect.Tests.JRPC.Middleware in 'MCPConnect.Tests.JRPC.Middleware.pas',
  MCPConnect.Tests.MCP.Middleware in 'MCPConnect.Tests.MCP.Middleware.pas',
  MCPConnect.Tests.Transport.Middleware in 'MCPConnect.Tests.Transport.Middleware.pas',
  MCPConnect.Tests.Transport.DefaultMiddleware in 'MCPConnect.Tests.Transport.DefaultMiddleware.pas',
  MCPConnect.Tests.MCP.AccessToken in 'MCPConnect.Tests.MCP.AccessToken.pas',
  MCPConnect.Tests.MCP.Authorization in 'MCPConnect.Tests.MCP.Authorization.pas',
  MCPConnect.Tests.MCP.Tools in 'MCPConnect.Tests.MCP.Tools.pas',
  MCPConnect.Tests.JRPC.Invoker in 'MCPConnect.Tests.JRPC.Invoker.pas',
  MCPConnect.Tests.Core.Utils in 'MCPConnect.Tests.Core.Utils.pas',
  MCPConnect.Tests.Configuration.Legacy in 'MCPConnect.Tests.Configuration.Legacy.pas',
  MCPConnect.Tests.MCP.Configuration in 'MCPConnect.Tests.MCP.Configuration.pas',
  MCPConnect.Tests.MCP.Server.Api in 'MCPConnect.Tests.MCP.Server.Api.pas',
  MCPConnect.Tests.Security.Token in 'MCPConnect.Tests.Security.Token.pas',
  MCPConnect.Tests.Security.Token.JOSE in 'MCPConnect.Tests.Security.Token.JOSE.pas',
  MCPConnect.Tests.Transport.OAuth in 'MCPConnect.Tests.Transport.OAuth.pas',
  MCPConnect.Tests.Transport.Headers in 'MCPConnect.Tests.Transport.Headers.pas',
  MCPConnect.Tests.WebMCP in 'MCPConnect.Tests.WebMCP.pas',
  MCPConnect.Tests.Transport.RequestHeaders in 'MCPConnect.Tests.Transport.RequestHeaders.pas',
  MCPConnect.Tests.Transport.RequestMeta in 'MCPConnect.Tests.Transport.RequestMeta.pas',
  MCPConnect.Tests.Transport.Status in 'MCPConnect.Tests.Transport.Status.pas',
  MCPConnect.Tests.Transport.ServerInfo in 'MCPConnect.Tests.Transport.ServerInfo.pas',
  MCPConnect.Tests.Transport.Caching in 'MCPConnect.Tests.Transport.Caching.pas',
  MCPConnect.Tests.Transport.MrtrCapabilities in 'MCPConnect.Tests.Transport.MrtrCapabilities.pas',
  MCPConnect.Tests.Transport.Progress in 'MCPConnect.Tests.Transport.Progress.pas',
  MCPConnect.Tests.MCP.StructuredContent in 'MCPConnect.Tests.MCP.StructuredContent.pas',
  MCPConnect.Tests.Transport.Discover in 'MCPConnect.Tests.Transport.Discover.pas',
  MCPConnect.Tests.Transport.Batch in 'MCPConnect.Tests.Transport.Batch.pas',
  MCPConnect.Tests.MCP.Errors in 'MCPConnect.Tests.MCP.Errors.pas',
  MCPConnect.Tests.MCP.Completion in 'MCPConnect.Tests.MCP.Completion.pas',
  MCPConnect.Tests.MCP.Elicitation in 'MCPConnect.Tests.MCP.Elicitation.pas',
  MCPConnect.Tests.MCP.Notifications in 'MCPConnect.Tests.MCP.Notifications.pas',
  MCPConnect.Tests.MCP.Prompts in 'MCPConnect.Tests.MCP.Prompts.pas',
  MCPConnect.Tests.MCP.Subscriptions in 'MCPConnect.Tests.MCP.Subscriptions.pas',
  MCPConnect.Tests.MCP.SubscriptionRegistry in 'MCPConnect.Tests.MCP.SubscriptionRegistry.pas',
  MCPConnect.Tests.MCP.Mrtr in 'MCPConnect.Tests.MCP.Mrtr.pas',
  MCPConnect.Tests.MCP.Response in 'MCPConnect.Tests.MCP.Response.pas',
  MCPConnect.Tests.MCP.RequestMeta in 'MCPConnect.Tests.MCP.RequestMeta.pas',
  MCPConnect.Tests.MCP.Resources in 'MCPConnect.Tests.MCP.Resources.pas',
  MCPConnect.Tests.MCP.Capabilities in 'MCPConnect.Tests.MCP.Capabilities.pas',
  MCPConnect.Tests.MCP.ToolNames in 'MCPConnect.Tests.MCP.ToolNames.pas',
  MCPConnect.Tests.MCP.ParamHeaders in 'MCPConnect.Tests.MCP.ParamHeaders.pas',
  MCPConnect.Tests.Transport.Logging in 'MCPConnect.Tests.Transport.Logging.pas',
  MCPConnect.Tests.Transport.SSE in 'MCPConnect.Tests.Transport.SSE.pas',
  MCPConnect.Tests.Transport.Subscriptions in 'MCPConnect.Tests.Transport.Subscriptions.pas',
  MCPConnect.Tests.Transport.Cancellation in 'MCPConnect.Tests.Transport.Cancellation.pas',
  MCPConnect.Tests.MCP.Pagination in 'MCPConnect.Tests.MCP.Pagination.pas',
  MCPConnect.Tests.Logging.Memory in 'MCPConnect.Tests.Logging.Memory.pas',
  MCPConnect.Tests.Metrics in 'MCPConnect.Tests.Metrics.pas',
  MCPConnect.Tests.Metrics.Otlp in 'MCPConnect.Tests.Metrics.Otlp.pas',
  MCPConnect.Tests.MCP.ToolCall in 'MCPConnect.Tests.MCP.ToolCall.pas',
  MCPConnect.Tests.Storage in 'MCPConnect.Tests.Storage.pas',
  MCPConnect.Tests.Storage.Configuration in 'MCPConnect.Tests.Storage.Configuration.pas',
  MCPConnect.Tests.MCP.Middleware.Caching in 'MCPConnect.Tests.MCP.Middleware.Caching.pas',
  MCPConnect.Tests.Types.RoundTrip in 'MCPConnect.Tests.Types.RoundTrip.pas',
  MCPConnect.Tests.Client in 'MCPConnect.Tests.Client.pas',
  MCPConnect.Tests.Client.Legacy in 'MCPConnect.Tests.Client.Legacy.pas',
  MCPConnect.Tests.Client.Stdio in 'MCPConnect.Tests.Client.Stdio.pas',
  MCPConnect.Tests.Client.Headers in 'MCPConnect.Tests.Client.Headers.pas',
  MCPConnect.Tests.Client.OAuth in 'MCPConnect.Tests.Client.OAuth.pas',
  MCPConnect.Tests.Client.Auth in 'MCPConnect.Tests.Client.Auth.pas',
  MCPConnect.Tests.Client.Cancel in 'MCPConnect.Tests.Client.Cancel.pas',
  MCPConnect.Tests.Client.Listener in 'MCPConnect.Tests.Client.Listener.pas',
  MCPConnect.Tests.Client.Trace in 'MCPConnect.Tests.Client.Trace.pas',
  MCPConnect.Tests.Client.ResultCheck in 'MCPConnect.Tests.Client.ResultCheck.pas',
  MCPConnect.Tests.Client.ModelMessages in 'MCPConnect.Tests.Client.ModelMessages.pas',
  MCPConnect.Tests.Client.ModelTools in 'MCPConnect.Tests.Client.ModelTools.pas',
  MCPConnect.Tests.Client.UriTemplate in 'MCPConnect.Tests.Client.UriTemplate.pas';

var
  runner : ITestRunner;
  results : IRunResults;
  logger : ITestLogger;
  nunitLogger : ITestLogger;
begin
  // The client tests spawn this executable as a stdio MCP server.
  if (ParamCount = 1) and SameText(ParamStr(1), '--stdio-server') then
  begin
    MCPConnect.Tests.Client.RunStdioServer;
    Exit;
  end;

  // ... as a child that reports the arguments and environment it was started with ...
  if (ParamCount >= 1) and SameText(ParamStr(1), '--print-args') then
  begin
    MCPConnect.Tests.Client.Stdio.RunPrintArgs;
    Exit;
  end;

  // ... as a pre-2026 stdio server, which refuses or ignores server/discover ...
  if (ParamCount = 1) and SameText(ParamStr(1), '--legacy-stdio-server') then
  begin
    MCPConnect.Tests.Client.Legacy.RunLegacyStdioServer(False);
    Exit;
  end;

  if (ParamCount = 1) and SameText(ParamStr(1), '--legacy-stdio-silent') then
  begin
    MCPConnect.Tests.Client.Legacy.RunLegacyStdioServer(True);
    Exit;
  end;

  // ... and as a stdio server that never ends on its own, to test Close.
  if (ParamCount = 1) and SameText(ParamStr(1), '--stdio-stubborn') then
  begin
    MCPConnect.Tests.Client.RunStubbornStdioServer;
    Exit;
  end;

  ReportMemoryLeaksOnShutdown := True;
{$IFDEF TESTINSIGHT}
  TestInsight.DUnitX.RunRegisteredTests;
  Exit;
{$ENDIF}
{$IFDEF DEBUG}
  DUnitX.Loggers.GUI.VCL.Run;
  Exit;
{$ENDIF}
  try
    //Check command line options, will exit if invalid
    TDUnitX.CheckCommandLine;
    //Create the test runner
    runner := TDUnitX.CreateRunner;
    //Tell the runner to use RTTI to find Fixtures
    runner.UseRTTI := True;
    //tell the runner how we will log things
    //Log to the console window
    logger := TDUnitXConsoleLogger.Create(true);
    runner.AddLogger(logger);
    //Generate an NUnit compatible XML File
    nunitLogger := TDUnitXXMLNUnitFileLogger.Create(TDUnitX.Options.XMLOutputFile);
    runner.AddLogger(nunitLogger);
    runner.FailsOnNoAsserts := False; //When true, Assertions must be made during tests;

    //Run tests
    results := runner.Execute;
    if not results.AllPassed then
      System.ExitCode := EXIT_ERRORS;

    {$IFNDEF CI}
    //We don't want this happening when running under CI.
    if TDUnitX.Options.ExitBehavior = TDUnitXExitBehavior.Pause then
    begin
      System.Write('Done.. press <Enter> key to quit.');
      System.Readln;
    end;
    {$ENDIF}
  except
    on E: Exception do
      System.Writeln(E.ClassName, ': ', E.Message);
  end;
end.
