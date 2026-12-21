namespace Loana.Mobile.PageModels;

public partial class ReviewPageModel : IStudyPageModel
{
    private readonly LoanaRepository _loanaRepository;

    public ReviewPageModel(LoanaRepository loanaRepository)
    {
        _loanaRepository = loanaRepository;
        Cards.AddRange(_loanaRepository.Review());
        NextCard();
    }

    public override async Task SwipedLeft()
    {
        if (CurrentCard is null || !ShowBack) return;
        var result = _loanaRepository.Scheduler.Promote(CurrentCard);
        await AppShell.DisplayToastAsync($"Good / {result.First().FormatInterval()}");
        NextCard();
    }

    public override async Task SwipedDown()
    {
        if (CurrentCard is null || !ShowBack) return;
        var result = _loanaRepository.Scheduler.Keep(CurrentCard);
        await AppShell.DisplayToastAsync($"Ok / {result.First().FormatInterval()}");
        NextCard();
    }

    public override async Task SwipedRight()
    {
        if (CurrentCard is null || !ShowBack) return;
        var result = _loanaRepository.Scheduler.Demote(CurrentCard);
        await AppShell.DisplayToastAsync($"Bad / {result.FormatInterval()}");
        NextCard();
    }

    public override async Task SwipedUp()
    {
        if (CurrentCard is null || !ShowBack) return;
        var result = _loanaRepository.Scheduler.Forget(CurrentCard);
        await AppShell.DisplayToastAsync($"Forgot / {result.FormatInterval()}");
        NextCard();
    }
}