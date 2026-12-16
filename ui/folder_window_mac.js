// Pre-warmed macOS folder chooser panel (JXA / AppKit) for BAPTA.
// Keeps NSOpenPanel ready in the background so "Choose folder..." opens instantaneously.
ObjC.import('AppKit');

const ACCESSORY = 1;
const OK = 1;

function activate(app) {
  if (app.respondsToSelector('activate')) app.activate;
  else app.activateIgnoringOtherApps(true);
}

function newPanel() {
  const panel = $.NSOpenPanel.openPanel;
  panel.canChooseFiles = false;
  panel.canChooseDirectories = true;
  panel.canCreateDirectories = true;
  panel.allowsMultipleSelection = false;
  panel.prompt = 'Choose';
  return panel;
}

function choose(app, panel, ask) {
  panel.message = ask.title || 'Choose a folder';
  if (ask.start) panel.directoryURL = $.NSURL.fileURLWithPathIsDirectory(ask.start, true);
  activate(app);
  try {
    return Number(panel.runModal) === OK ? panel.URL.path.js : null;
  } finally {
    panel.orderOut($());
    app.hide($());
  }
}

function run() {
  const app = $.NSApplication.sharedApplication;
  app.setActivationPolicy(ACCESSORY);
  let panel = newPanel();
  const input = $.NSFileHandle.fileHandleWithStandardInput;
  const output = $.NSFileHandle.fileHandleWithStandardOutput;
  const say = answer => output.writeData($(JSON.stringify(answer) + '\n').dataUsingEncoding($.NSUTF8StringEncoding));
  let buffer = '';
  ObjC.registerSubclass({
    name: 'BaptaFolderRequests',
    methods: {
      'arrived:': {
        types: ['void', ['id']],
        implementation: note => {
          const data = note.userInfo.objectForKey($.NSFileHandleNotificationDataItem);
          if (Number(data.length) === 0) { app.terminate($()); return; }
          buffer += $.NSString.alloc.initWithDataEncoding(data, $.NSUTF8StringEncoding).js;
          let end;
          while ((end = buffer.indexOf('\n')) >= 0) {
            const line = buffer.slice(0, end).trim();
            buffer = buffer.slice(end + 1);
            if (!line) continue;
            let answer;
            try { answer = {path: choose(app, panel, JSON.parse(line))}; } catch (e) { answer = {error: String(e)}; }
            say(answer);
            panel = newPanel();
          }
          input.readInBackgroundAndNotify;
        },
      },
    },
  });
  const requests = $.BaptaFolderRequests.alloc.init;
  $.NSNotificationCenter.defaultCenter.addObserverSelectorNameObject(
    requests, 'arrived:', $.NSFileHandleReadCompletionNotification, input);
  input.readInBackgroundAndNotify;
  say({ready: true});
  app.run;
}
