package net.p3pp3rf1y.sophisticatedbackpacks.client.init;

import net.neoforged.neoforge.client.event.RegisterColorHandlersEvent;
import net.p3pp3rf1y.sophisticatedbackpacks.backpack.BackpackItem;
import net.p3pp3rf1y.sophisticatedbackpacks.backpack.wrapper.BackpackRenderInfo;
import net.p3pp3rf1y.sophisticatedbackpacks.upgrades.sleeping.SleepingUpgradeItem;

import static net.p3pp3rf1y.sophisticatedbackpacks.init.ModItems.*;

public class ModItemColors {
	private ModItemColors() {
	}

	public static void registerItemColorHandlers(RegisterColorHandlersEvent.Item event) {
		event.register((backpack, layer) -> {
			if (layer > 2 || !(backpack.getItem() instanceof BackpackItem)) {
				return -1;
			}
			if (layer == 0) {
				return BackpackItem.getMainColor(backpack);
			} else if (layer == 1) {
				return BackpackItem.getAccentColor(backpack);
			} else if (layer == 2) {
				return BackpackRenderInfo.getSleepingBagColor(backpack) | 0xFF_000000;
			}
			return -1;
		}, BACKPACK.get(), COPPER_BACKPACK.get(), IRON_BACKPACK.get(), GOLD_BACKPACK.get(), DIAMOND_BACKPACK.get(), NETHERITE_BACKPACK.get());
		event.register((stack, layer) -> layer == 1 ? SleepingUpgradeItem.getColor(stack) | 0xFF_000000 : -1, SLEEPING_UPGRADE.get());
		event.register((stack, layer) -> layer == 0 ? SleepingUpgradeItem.getColor(stack) | 0xFF_000000 : -1, SLEEPING_BAG_PREVIEW.get());
	}
}
