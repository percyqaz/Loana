namespace Loana.Mobile.PageModels;

public class LearnPageModel : IStudyPageModel
{
    private readonly LoanaRepository _loanaRepository;

    public LearnPageModel(LoanaRepository loanaRepository)
    {
        _loanaRepository = loanaRepository;
        Cards.AddRange(_loanaRepository.Learn());
        NextCard();
    }

    public override async Task SwipedLeft()
    {
        if (CurrentCard is null || !ShowBack) return;
        var result = _loanaRepository.Scheduler.Learn(CurrentCard);
        await AppShell.DisplayToastAsync($"Learnt / {result.FormatInterval()}");
        NextCard();
    }

    public override async Task SwipedDown()
    {
        if (CurrentCard is null || !ShowBack) return;
        Cards.Add(CurrentCard);
        await AppShell.DisplayToastAsync($"Ok!");
        NextCard();
    }

    public override async Task SwipedRight()
    {
        if (CurrentCard is null || !ShowBack) return;
        Cards.Insert(Math.Min(Cards.Count, 4), CurrentCard);
        await AppShell.DisplayToastAsync($"Bad!");
        NextCard();
    }

    public override async Task SwipedUp()
    {
        if (CurrentCard is null || !ShowBack) return;
        _loanaRepository.Scheduler.Bury(CurrentCard.Key);
        await AppShell.DisplayToastAsync($"Buried!");
        NextCard();
    }
}