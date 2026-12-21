namespace Loana.Mobile.PageModels;

public partial class SyncPageModel(LoanaRepository _loanaRepository) : ObservableObject
{
    [ObservableProperty]
    private string _address = "192.168.2.164";

    [RelayCommand]
    private async Task SyncProgress()
    {
        if (Address == "") return;
        _loanaRepository.SyncProgress(Address);
        await AppShell.DisplayToastAsync("Synced progress!");
    }

    [RelayCommand]
    private async Task DownloadWords()
    {
        if (Address == "") return;
        _loanaRepository.DownloadWords(Address);
        await AppShell.DisplayToastAsync("Downloaded wordlists!");
    }

    [RelayCommand]
    private async Task Reset()
    {
        _loanaRepository.Scheduler.Clear();
        await AppShell.DisplayToastAsync("Reset data!");
    }
}