package bwapi;

/**
 * The one place that every command to the game passes. It is not part of JBWAPI: the campaign's limits are enforced here.
 *
 * <p>Unit.issueCommand asks the rule before a command is queued for StarCraft, so a command the rule refuses never
 * reaches the game, whichever part of the bot sent it. After that the tape hears what is really sent.
 */
public final class CommandGate {

    /** Decides whether a unit command may be sent. */
    public interface Rule {
        boolean allows(Unit unit, UnitCommand command);
    }

    /** The rule in force, or null if everything may pass. */
    public static volatile Rule rule = null;

    static boolean allows(final Unit unit, final UnitCommand command) {
        final Rule current = rule;
        return current == null || current.allows(unit, command);
    }

    /**
     * Hears of everything sent to the game: whether it is a unit command, and its numbers.
     * If it answers false, that is not sent.
     */
    public interface Tape {
        boolean sent(boolean unitCommand, int... numbers);
    }

    /** The tape that listens, or null if there is none. */
    public static volatile Tape tape = null;

    static boolean passes(final boolean unitCommand, final int... numbers) {
        final Tape current = tape;
        return current == null || current.sent(unitCommand, numbers);
    }

    /**
     * Sends what a tape has heard before, past the tape. The tape may come from a game under other limits, so a unit
     * command still has to pass this rule, if there is one.
     *
     * @param numbers for a unit command: type, unit, target or -1, x, y, extra; for a game command: type and two values
     * @return whether it was sent
     */
    public static boolean send(final Game game, final boolean unitCommand, final int[] numbers, final Rule judge) {
        if (unitCommand && judge != null) {
            final Unit unit = game.getUnit(numbers[1]);
            if (unit == null || !judge.allows(unit, UnitCommand.heard(
                    unit,
                    numbers[0],
                    numbers[2] < 0 ? null : game.getUnit(numbers[2]),
                    numbers[3],
                    numbers[4],
                    numbers[5]))) {
                return false;
            }
        }
        game.enqueueOrDo(unitCommand
                ? SideEffect.addUnitCommand(numbers[0], numbers[1], numbers[2], numbers[3], numbers[4], numbers[5])
                : SideEffect.addCommand(CommandType.values()[numbers[0]], numbers[1], numbers[2]));
        return true;
    }

    private CommandGate() {
    }
}
