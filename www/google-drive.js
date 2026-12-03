(function () {
  "use strict";

  function notify(message) {
    if (window.Shiny && Shiny.setInputValue) {
      Shiny.setInputValue("google_drive_error", message, { priority: "event" });
    } else {
      window.alert(message);
    }
  }

  function registerMessageHandler() {
    if (!window.Shiny || !Shiny.addCustomMessageHandler || registerMessageHandler.done) {
      return;
    }
    registerMessageHandler.done = true;
    Shiny.addCustomMessageHandler("clear_google_drive_selection", function (message) {
      Shiny.setInputValue("google_drive_selection", null, { priority: "event" });
    });
  }

  document.addEventListener("DOMContentLoaded", registerMessageHandler);
  document.addEventListener("shiny:connected", registerMessageHandler);
  registerMessageHandler();

  function openPicker(action) {
    var controls = document.getElementById("google_drive_controls");
    if (!controls) {
      notify("Google Drive is not configured for this app.");
      return;
    }
    if (!window.google || !google.accounts || !google.accounts.oauth2 || !window.gapi) {
      notify("Google Drive services are still loading. Please try again.");
      return;
    }

    var clientId = controls.getAttribute("data-client-id");
    var apiKey = controls.getAttribute("data-api-key");
    var appId = controls.getAttribute("data-app-id");

    var tokenClient = google.accounts.oauth2.initTokenClient({
      client_id: clientId,
      scope: "https://www.googleapis.com/auth/drive.file",
      callback: function (tokenResponse) {
        if (!tokenResponse || !tokenResponse.access_token) {
          notify("Google did not provide Drive access. Please try again.");
          return;
        }

        gapi.load("picker", {
          callback: function () {
            var builder = new google.picker.PickerBuilder()
              .setDeveloperKey(apiKey)
              .setAppId(appId)
              .setOAuthToken(tokenResponse.access_token)
              .setOrigin(window.location.protocol + "//" + window.location.host)
              .setTitle(action === "open" ? "Open REDD-Abacus project" : "Choose a Drive folder or project archive")
              .setCallback(function (data) {
                if (data.action !== google.picker.Action.PICKED || !data.docs || !data.docs.length) {
                  return;
                }

                var doc = data.docs[0];
                Shiny.setInputValue("google_drive_selection", {
                  action: action,
                  file_id: doc.id,
                  name: doc.name || "redd_abacus_project.zip",
                  mime_type: doc.mimeType || "",
                  access_token: tokenResponse.access_token
                }, { priority: "event" });
              });

            if (action === "open") {
              builder.addView(
                new google.picker.DocsView()
                  .setMimeTypes("application/zip,application/x-zip-compressed")
              );
            } else {
              builder
                .addView(new google.picker.DocsView(google.picker.ViewId.FOLDERS).setSelectFolderEnabled(true))
                .addView(
                  new google.picker.DocsView()
                    .setMimeTypes("application/zip,application/x-zip-compressed")
                );
            }

            builder.build().setVisible(true);
          }
        });
      },
      error_callback: function (error) {
        notify("Google Drive sign-in failed: " + (error && error.type ? error.type : "unknown error"));
      }
    });

    tokenClient.requestAccessToken();
  }

  window.reddAbacusDrive = {
    openPicker: openPicker
  };

})();
