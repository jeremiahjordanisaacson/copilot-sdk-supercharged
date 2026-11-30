Pod::Spec.new do |s|
  s.name         = "CopilotObjCSDK"
  s.version      = "3.1.1"
  s.summary      = "Objective-C SDK for the GitHub Copilot CLI"
  s.description  = <<-DESC
    The Copilot Objective-C SDK provides a native Objective-C interface
    for communicating with the GitHub Copilot CLI server via JSON-RPC 2.0
    over stdio. Create sessions, send messages, define custom tools,
    and handle streaming events with idiomatic Objective-C patterns.
  DESC

  s.homepage     = "https://github.com/jeremiahjordanisaacson/copilot-sdk-supercharged"
  s.license      = { :type => "MIT", :file => "LICENSE" }
  s.author       = { "GitHub" => "copilot@github.com" }

  s.ios.deployment_target     = "16.0"
  s.osx.deployment_target     = "13.0"
  s.tvos.deployment_target    = "16.0"
  s.watchos.deployment_target = "9.0"

  # Release tags of this repository are "vX.Y.Z". When CocoaPods fetches this source, paths are
  # relative to the repository root (objc/src); for a local `:path` pod they are relative to
  # this directory (src), so both layouts are listed.
  s.source       = { :git => "https://github.com/jeremiahjordanisaacson/copilot-sdk-supercharged.git", :tag => "v#{s.version}" }

  s.source_files  = "objc/src/**/*.{h,m}", "src/**/*.{h,m}"
  s.public_header_files = "objc/src/**/*.h", "src/**/*.h"

  s.frameworks = "Foundation"
  s.requires_arc = true
end
