package net.p3pp3rf1y.sophisticatedbackpacks.backpack;

import com.mojang.datafixers.DSL;
import com.mojang.datafixers.DataFix;
import com.mojang.datafixers.DataFixUtils;
import com.mojang.datafixers.DataFixer;
import com.mojang.datafixers.TypeRewriteRule;
import com.mojang.datafixers.Typed;
import com.mojang.datafixers.functions.PointFreeRule;
import com.mojang.datafixers.schemas.Schema;
import com.mojang.datafixers.types.Type;
import com.mojang.logging.LogUtils;
import com.mojang.serialization.DataResult;
import com.mojang.serialization.Dynamic;
import net.minecraft.nbt.CompoundTag;
import net.minecraft.nbt.ListTag;
import net.minecraft.nbt.NbtOps;
import net.minecraft.nbt.Tag;
import net.minecraft.resources.DelegatingOps;
import net.minecraft.util.datafix.fixes.References;
import net.p3pp3rf1y.sophisticatedcore.SophisticatedCore;
import org.slf4j.Logger;

import java.util.Collections;
import java.util.IdentityHashMap;
import java.util.Map;
import java.util.function.Consumer;

final class LegacyBackpackItemMigration {
	private static final Logger LOGGER = LogUtils.getLogger();
	private static final int MINECRAFT_1_21_1_DATA_VERSION = 3955;
	private static final Map<Schema, OpaqueComponentsFix> OPAQUE_COMPONENTS_FIXES = Collections.synchronizedMap(new IdentityHashMap<>());

	private final DataFixer fixer;
	private final int sourceVersion;
	private final int targetVersion;
	private final OpaqueComponentsFix opaqueComponentsFix;
	private final MigrationOps migrationOps = new MigrationOps(this);

	LegacyBackpackItemMigration(DataFixer fixer, int sourceVersion, int targetVersion) {
		this.fixer = fixer;
		this.sourceVersion = sourceVersion;
		this.targetVersion = targetVersion;
		opaqueComponentsFix = OPAQUE_COMPONENTS_FIXES.computeIfAbsent(fixer.getSchema(DataFixUtils.makeKey(targetVersion)), OpaqueComponentsFix::new);
	}

	static boolean needsMigration(int sourceVersion, int targetVersion) {
		return sourceVersion >= MINECRAFT_1_21_1_DATA_VERSION && sourceVersion < targetVersion;
	}

	void update(CompoundTag data) {
		Tag backpacks = data.get("backpackContents");
		if (backpacks instanceof ListTag list) {
			list.compoundStream().forEach(entry -> entry.getCompound("contents").ifPresent(this::updateContents));
		} else if (backpacks instanceof CompoundTag map) {
			for (String uuid : map.keySet()) {
				map.getCompound(uuid).ifPresent(this::updateContents);
			}
		}
	}

	private void updateContents(CompoundTag contents) {
		contents.getCompound("inventory").ifPresent(inventory -> {
			updateStackList(inventory, "Items");
			updateStackList(inventory, "stacks");
		});
		contents.getCompound("upgradeInventory").ifPresent(upgrades -> updateStackList(upgrades, "Items"));
		contents.getCompound("upgrades").ifPresent(upgrades -> updateStackList(upgrades, "stacks"));
		contents.getCompound("tank").ifPresent(tank -> updateStackList(tank, "fluidContainers"));
		contents.getCompound("settings").ifPresent(settings -> {
			updateMemory(settings);
			settings.getCompound("categories").ifPresent(this::updateMemory);
		});
	}

	private void updateMemory(CompoundTag settings) {
		settings.getCompound("memory").flatMap(memory -> memory.getCompound("slotFilterStacks")).ifPresent(stacks -> {
			for (String slot : stacks.keySet()) {
				stacks.getCompound(slot).ifPresent(stack -> stacks.put(slot, updateStack(stack)));
			}
		});
	}

	private void updateStackList(CompoundTag contents, String key) {
		contents.getList(key).ifPresent(stacks -> {
			for (int i = 0; i < stacks.size(); i++) {
				if (stacks.get(i) instanceof CompoundTag stack) {
					stacks.set(i, updateStack(stack));
				}
			}
		});
	}

	private void visitCompoundList(CompoundTag components, String key, Consumer<CompoundTag> visitor) {
		components.getList(key).ifPresent(slots -> slots.compoundStream().forEach(visitor));
	}

	private void updateModComponents(CompoundTag components) {
		visitCompoundList(components, SophisticatedCore.MOD_ID + ":lenient_container", this::updateSlot);
		visitCompoundList(components, SophisticatedCore.MOD_ID + ":cooking_inventory", this::updateSlot);
		components.getCompound(SophisticatedCore.MOD_ID + ":filter_attributes")
				.ifPresent(filter -> visitCompoundList(filter, "filter_items", this::updateSlot));
		components.getCompound(SophisticatedCore.MOD_ID + ":input_filter_attributes")
				.ifPresent(filter -> visitCompoundList(filter, "filter_items", this::updateSlot));
		components.getCompound(SophisticatedCore.MOD_ID + ":fuel_filter_attributes")
				.ifPresent(filter -> visitCompoundList(filter, "filter_items", this::updateSlot));
		String inputItem = SophisticatedCore.MOD_ID + ":input_item";
		components.getCompound(inputItem).ifPresent(stack -> components.put(inputItem, updateStack(stack)));
	}

	private void updateSlot(CompoundTag slot) {
		slot.getCompound("item").ifPresent(item -> slot.put("item", updateStack(item)));
	}

	private CompoundTag updateStack(CompoundTag stack) {
		if (stack.getString("id").isEmpty()) {
			return stack;
		}
		Tag updated = fixer.update(References.ITEM_STACK, new Dynamic<>(NbtOps.INSTANCE, stack), sourceVersion, targetVersion).getValue();
		if (updated instanceof CompoundTag compound) {
			return opaqueComponentsFix.update(migrationOps, compound);
		}
		return stack;
	}

	private static final class MigrationOps extends DelegatingOps<Tag> {
		private final LegacyBackpackItemMigration migration;

		private MigrationOps(LegacyBackpackItemMigration migration) {
			super(NbtOps.INSTANCE);
			this.migration = migration;
		}
	}

	private static final class OpaqueComponentsFix extends DataFix {
		private final Type<?> itemStackType;
		private final TypeRewriteRule componentRule;

		private OpaqueComponentsFix(Schema schema) {
			super(schema, false);
			itemStackType = schema.getTypeRaw(References.ITEM_STACK);
			componentRule = getRule();
		}

		@Override
		protected TypeRewriteRule makeRule() {
			return fixTypeEverywhereTyped("Sophisticated backpack legacy item components", getInputSchema().getType(References.DATA_COMPONENTS),
					OpaqueComponentsFix::updateRemainder);
		}

		private static Typed<?> updateRemainder(Typed<?> components) {
			MigrationOps ops = (MigrationOps) components.getOps();
			return components.update(DSL.remainderFinder(), remainder -> {
				if (!(remainder.getValue() instanceof CompoundTag compound)) {
					return remainder;
				}
				CompoundTag copy = compound.copy();
				ops.migration.updateModComponents(copy);
				return new Dynamic<>(ops, copy);
			});
		}

		private CompoundTag update(MigrationOps ops, CompoundTag stack) {
			DataResult<Tag> result = itemStackType.readAndWrite(ops, itemStackType, componentRule, PointFreeRule.nop(), stack);
			if (result.result().orElse(null) instanceof CompoundTag compound) {
				return compound;
			}
			LOGGER.warn("Could not migrate Sophisticated components for legacy item {}: {}", stack.getStringOr("id", "<unknown>"),
					result.error().map(DataResult.Error::message).orElse("expected a compound result"));
			return stack;
		}
	}
}
