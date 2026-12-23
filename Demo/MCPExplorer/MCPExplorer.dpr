program MCPExplorer;

{
  ==============================================================================
   MCPConnect demo - MCP Explorer, a VCL client
  ==============================================================================

  Connects to any MCP server, over Streamable HTTP or by launching a stdio one,
  and shows what it exposes: identity, capabilities, instructions, tools,
  resources, resource templates and prompts, and the traffic it all took. Tools can
  be called, resources read, prompts expanded.

    * MCPExplorer.Form.Main   the UI. Every control is on the form at design time:
                              open it in the Form Designer to change the layout.
    * MCPExplorer.Form.Splash the splash screen; MCPExplorer.Images holds the logos.
    * MCPExplorer.Frame.ToolForm, .Frame.Field
                              the arguments of a tool as a form, a frame for each.
    * MCPExplorer.ToolFields  how each parameter is edited, from the inputSchema.
    * MCPExplorer.Connection  the MCP half: TMCPClient, its transports and the lists.
                              No VCL in it, so it is the unit to read (or to reuse).
    * MCPExplorer.JSONFile    a class that Neon reads from a JSON file and writes back.
                              On it: .Config, the connection profiles; .ClientConfig, the
                              servers of another MCP client; .Definitions, the export.
    * MCPExplorer.Secrets     encrypts the secrets of a profile: a Neon serializer.
    * MCPExplorer.Describe    turns a tool, a resource or a prompt into text.
    * MCPExplorer.CallEvents  the progress and the log messages of a call.
    * MCPExplorer.Content     turns what a call brought back into text.
    * MCPExplorer.UriTemplate expands the URI template of a resource.
    * MCPExplorer.ToolCall    the arguments and the result of a tool call, as text.
    * MCPExplorer.ResultCheck compares the result of a tool with its outputSchema.
    * MCPExplorer.Checks      looks for mistakes in what the server declares.
    * MCPExplorer.Traffic     the events of TMCPClient.OnTrace, each answer paired to its
                              request.

  Nothing runs on the server by itself: it takes the Call, Read and Get buttons.

  The project compiles the MCPConnect units straight from ..\..\Source, so there
  is no package to install. See README.md.
}

uses
  Vcl.Forms,
  MCPExplorer.Form.Main in 'MCPExplorer.Form.Main.pas' {frmMain},
  MCPExplorer.Form.Splash in 'MCPExplorer.Form.Splash.pas' {frmSplash},
  MCPExplorer.Images in 'MCPExplorer.Images.pas' {dmImages: TDataModule},
  MCPExplorer.Frame.Field in 'MCPExplorer.Frame.Field.pas' {fraField: TFrame},
  MCPExplorer.Frame.ToolForm in 'MCPExplorer.Frame.ToolForm.pas' {fraToolForm: TFrame},
  MCPExplorer.Connection in 'MCPExplorer.Connection.pas',
  MCPExplorer.JSONFile in 'MCPExplorer.JSONFile.pas',
  MCPExplorer.Secrets in 'MCPExplorer.Secrets.pas',
  MCPExplorer.Config in 'MCPExplorer.Config.pas',
  MCPExplorer.ClientConfig in 'MCPExplorer.ClientConfig.pas',
  MCPExplorer.Definitions in 'MCPExplorer.Definitions.pas',
  MCPExplorer.Describe in 'MCPExplorer.Describe.pas',
  MCPExplorer.CallEvents in 'MCPExplorer.CallEvents.pas',
  MCPExplorer.Content in 'MCPExplorer.Content.pas',
  MCPExplorer.UriTemplate in 'MCPExplorer.UriTemplate.pas',
  MCPExplorer.ToolCall in 'MCPExplorer.ToolCall.pas',
  MCPExplorer.ToolFields in 'MCPExplorer.ToolFields.pas',
  MCPExplorer.ResultCheck in 'MCPExplorer.ResultCheck.pas',
  MCPExplorer.Checks in 'MCPExplorer.Checks.pas',
  MCPExplorer.Traffic in 'MCPExplorer.Traffic.pas';

{$R *.res}

begin
  ReportMemoryLeaksOnShutdown := True;
  Application.Initialize;
  Application.MainFormOnTaskbar := True;
  Application.Title := 'MCP Explorer';
  // First: the forms take their logos from it
  Application.CreateForm(TdmImages, dmImages);
  TfrmSplash.Display;
  Application.CreateForm(TfrmMain, frmMain);
  Application.Run;
end.
