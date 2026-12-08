using System;
using System.ComponentModel;
using System.Diagnostics;
using System.IO;

internal static class CargoBuildCacheLauncher
{
    private static int Main(string[] args)
    {
        if (args.Length != 2)
            return 87;

        var startInfo = new ProcessStartInfo
        {
            FileName = Path.Combine(Environment.SystemDirectory, @"WindowsPowerShell\v1.0\powershell.exe"),
            Arguments = string.Format("-NoProfile -NonInteractive -ExecutionPolicy Bypass -File \"{0}\" -Pruner \"{1}\" -RecordStatus", args[0], args[1]),
            UseShellExecute = false,
            CreateNoWindow = true,
        };

        try
        {
            using (var worker = Process.Start(startInfo))
            {
                worker.WaitForExit();
                return worker.ExitCode;
            }
        }
        catch (Win32Exception error)
        {
            return error.NativeErrorCode;
        }
    }
}
