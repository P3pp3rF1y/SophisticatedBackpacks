package net.p3pp3rf1y.sophisticatedbackpacks.compat.recipeviewers.common.subtypes;

import net.minecraft.world.item.Item;
import net.minecraftforge.registries.RegistryObject;
import net.p3pp3rf1y.sophisticatedbackpacks.backpack.BackpackItem;
import net.p3pp3rf1y.sophisticatedbackpacks.init.ModItems;
import net.p3pp3rf1y.sophisticatedbackpacks.upgrades.sleeping.SleepingUpgradeItem;
import net.p3pp3rf1y.sophisticatedcore.compat.recipeviewers.common.subtypes.PropertyBasedSubtypeInterpreter;

import java.util.HashMap;
import java.util.Map;

public class SubtypeInterpreters {
	private static final PropertyBasedSubtypeInterpreter backpackSubtypeInterpreter = new BackpackSubtypeInterpreter();
	private static final PropertyBasedSubtypeInterpreter sleepingUpgradeSubtypeInterpreter = new SleepingUpgradeSubtypeInterpreter();

	public static Map<Item, PropertyBasedSubtypeInterpreter> getSubtypeInterpreters() {
		return new HashMap<>() {
			{
				ModItems.ITEMS.getEntries().stream().flatMap(RegistryObject::stream).filter(BackpackItem.class::isInstance)
						.forEach(item -> put(item, backpackSubtypeInterpreter));
				put(ModItems.SLEEPING_UPGRADE.get(), sleepingUpgradeSubtypeInterpreter);
			}
		};
	}

	private static class SleepingUpgradeSubtypeInterpreter extends PropertyBasedSubtypeInterpreter {
		private SleepingUpgradeSubtypeInterpreter() {
			addProperty(stack -> SleepingUpgradeItem.getCustomColor(stack).orElse(null), "fabricColor", String::valueOf);
		}
	}
}
